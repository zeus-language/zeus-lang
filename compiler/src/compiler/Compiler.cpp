#include "Compiler.h"

#include <fstream>
#include <iostream>
#include <optional>
#include <parser/Parser.h>

#include "ast/FunctionDefinition.h"
#include "ast/UseModule.h"
#include "backends/llvm_backend.h"
#include "parser/module.h"
#include "types/TypeChecker.h"

namespace compiler {
    bool compile(CompilerOptions options, const std::string &moduleName,
                 std::ostream &errorStream,
                 std::ostream &outputStream,
                 const std::shared_ptr<parser::Module> &module,
                 const std::vector<std::shared_ptr<types::VariableType> > &registeredTypes) {
        return llvm_backend::generateExecutable(options, moduleName, errorStream, outputStream,
                                                module, registeredTypes);
    }

    std::optional<std::string> read_file(const std::filesystem::path &inputPath) {
        std::ifstream file;
        std::istringstream is;

        if (is_directory(inputPath)) {
            std::cerr << "Error: " << inputPath.string() << " is a directory" << std::endl;
            return std::nullopt;
        }

        file.open(inputPath, std::ios::binary);
        if (!file.is_open()) {
            return std::nullopt;
        }
        file.seekg(0, std::ios::end);
        std::streamsize size = file.tellg();
        std::string buffer(size, ' ');
        file.seekg(0);
        file.read(&buffer[0], size);
        return buffer;
    }

    bool parse_and_compile(const compiler::CompilerOptions &options,
                           const env::Environment &environment,
                           modules::ModuleCache &moduleCache,
                           const std::filesystem::path &inputPath,
                           std::ostream &errorStream,
                           std::ostream &outputStream) {
        const auto content = read_file(inputPath);
        if (!content.has_value()) {
            errorStream << "Error: Could not read file " << inputPath.string() << std::endl;
            return false;
        }
        const auto tokens = lexer::lex_file(inputPath.string(), content.value(), !options.parseComments);

        auto result = parser::parse_tokens(tokens);
        const SourceLocation location = result.module->modulePath().empty()
                                            ? SourceLocation{}
                                            : result.module->modulePath()[0].source_location;
        result.module->setModulePath({Token(inputPath.filename().string(), Token::IDENTIFIER, location)});

        modules::include_modules(options.stdlibDirectories, moduleCache, environment, options.parseComments, result);
        for (const auto &message: result.messages) {
            message.msg(errorStream, options.colorOutput);
        }
        types::TypeCheckResult typeCheckResult;
        auto typeCheckOptions = types::TypeCheckOptions{
            .checkUsage = options.checkUsage
        };
        types::type_check(result.module, environment, typeCheckOptions, typeCheckResult);
        for (auto &mod: result.module->modules) {
            moduleCache.addModule(mod->sourceFilePath.string(), mod);
        }
        for (const auto &message: typeCheckResult.messages) {
            message.msg(errorStream, options.colorOutput);
        }
        bool isOk = false;
        if (!result.hasError() && !typeCheckResult.hasError()) {
            isOk = compile(options, inputPath.filename().replace_extension().string(), errorStream, outputStream,
                           result.module, typeCheckResult.registeredTypes);
        }
        typeCheckResult.registeredTypes.clear();
        result.module = nullptr;
        return isOk;
    }

    void parse_and_typecheck(const CompilerOptions &options, const env::Environment &environment,
                             modules::ModuleCache &moduleCache, const std::filesystem::path &inputPath,
                             std::ostream &errorStream) {
        const auto content = read_file(inputPath);
        if (!content.has_value()) {
            errorStream << "Error: Could not read file " << inputPath.string() << std::endl;
            return;
        }
        const auto tokens = lexer::lex_file(inputPath.string(), content.value(), !options.parseComments);

        auto result = parser::parse_tokens(tokens);
        const SourceLocation location = result.module->modulePath().empty()
                                            ? SourceLocation{}
                                            : result.module->modulePath()[0].source_location;
        result.module->setModulePath({Token(inputPath.filename().string(), Token::IDENTIFIER, location)});

        modules::include_modules(options.stdlibDirectories, moduleCache, environment, options.parseComments, result);
        for (const auto &message: result.messages) {
            message.msg(errorStream, options.colorOutput);
        }
        types::TypeCheckResult typeCheckResult;
        auto typeCheckOptions = types::TypeCheckOptions{
            .checkUsage = options.checkUsage
        };
        types::type_check(result.module, environment, typeCheckOptions, typeCheckResult);
        for (auto &mod: result.module->modules) {
            moduleCache.addModule(mod->sourceFilePath.string(), mod);
        }
        for (const auto &message: typeCheckResult.messages) {
            message.msg(errorStream, options.colorOutput);
        }

        typeCheckResult.registeredTypes.clear();
        result.module = nullptr;
    }

    void parse_and_dump_ast(const CompilerOptions &options, const env::Environment &environment,
                            modules::ModuleCache &moduleCache, const std::filesystem::path &inputPath,
                            std::ostream &ostream, std::ostream &errorStream) {
        const auto content = read_file(inputPath);
        if (!content.has_value()) {
            errorStream << "Error: Could not read file " << inputPath.string() << std::endl;
            return;
        }
        const auto tokens = lexer::lex_file(inputPath.string(), content.value(), !options.parseComments);

        auto result = parser::parse_tokens(tokens);
        const SourceLocation location = result.module->modulePath().empty()
                                            ? SourceLocation{}
                                            : result.module->modulePath()[0].source_location;
        result.module->setModulePath({Token(inputPath.filename().string(), Token::IDENTIFIER, location)});

        modules::include_modules(options.stdlibDirectories, moduleCache, environment, options.parseComments, result);
        for (const auto &message: result.messages) {
            message.msg(errorStream, options.colorOutput);
        }
        types::TypeCheckResult typeCheckResult;
        auto typeCheckOptions = types::TypeCheckOptions{
            .checkUsage = options.checkUsage
        };
        types::type_check(result.module, environment, typeCheckOptions, typeCheckResult);
        for (auto &mod: result.module->modules) {
            moduleCache.addModule(mod->sourceFilePath.string(), mod);
        }
        for (const auto &message: typeCheckResult.messages) {
            message.msg(errorStream, options.colorOutput);
        }

        typeCheckResult.registeredTypes.clear();
        printer::PrintSettings settings{};
        result.module->dumpAst(settings, ostream);

        result.module = nullptr;
    }
}
