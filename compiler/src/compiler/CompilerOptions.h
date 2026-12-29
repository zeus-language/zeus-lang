#pragma once
#include <filesystem>
#include <optional>
#include <vector>
#include <set>

namespace compiler {
    enum class BuildMode {
        Debug,
        Release
    };

    struct CompilerOptions {
        BuildMode buildMode = BuildMode::Debug;

        std::filesystem::path outputDirectory;
        std::set<std::filesystem::path> stdlibDirectories;
        std::vector<std::filesystem::path> includeDirectories;
        std::vector<std::filesystem::path> libraryDirectories;
        std::vector<std::string> flags;
        std::string compilerPath;
        bool runProgram = false;
        bool printLLVMIR = false;
        bool printAST = false;
        bool colorOutput = true;
        bool ggdb = false;
        bool checkUsage = true;
        bool dumpAst = false;
        std::vector<std::string> runArguments;
        std::optional<std::string> fuseLd = std::nullopt;
        bool parseComments = false;
    };

    std::string shiftarg(std::vector<std::string> &args);

    CompilerOptions parseCompilerOptions(std::vector<std::string> &argList);
}
