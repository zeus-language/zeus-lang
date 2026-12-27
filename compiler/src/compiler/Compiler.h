#pragma once
#include <vector>

#include <ast/ASTNode.h>
#include "CompilerOptions.h"
#include "Environment.h"
#include "parser/module.h"


namespace compiler {
    [[nodiscard]] bool compile(CompilerOptions options, const std::string &moduleName,
                               std::ostream &errorStream,
                               std::ostream &outputStream,
                               const std::shared_ptr<parser::Module> &module,
                               const std::vector<std::shared_ptr<types::VariableType> > &registeredTypes);

    [[nodiscard]] bool parse_and_compile(const CompilerOptions &options, const env::Environment &environment,
                                         modules::ModuleCache &moduleCache, const std::filesystem::path &inputPath,
                                         std::ostream &errorStream, std::ostream &outputStream);

    void parse_and_typecheck(const CompilerOptions &options, const env::Environment &environment,
                             modules::ModuleCache &moduleCache, const std::filesystem::path &inputPath,
                             std::ostream &errorStream);

    void parse_and_dump_ast(const CompilerOptions &options, const env::Environment &environment,
                            modules::ModuleCache &moduleCache, const std::filesystem::path &inputPath,
                            std::ostream &ostream, std::ostream &errorStream);
}
