#include <filesystem>
#include <fstream>
#include <iostream>
#include "magic_enum/magic_enum.hpp"
#include "parser/Parser.h"
#include "compiler/Compiler.h"

std::optional<std::string> read_file(const std::filesystem::path &inputPath) {
    std::ifstream file;
    std::istringstream is;

    file.open(inputPath, std::ios::in);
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

using namespace std::literals;

static void printHelp(const std::string &program) {
    std::cout << "Usage: " + program + " [options] file...\n";
    std::cout << "Options:\n";
    std::cout << "  --run\t\t\tRuns the compiled program\n";
    std::cout << "  --debug\t\tCreates a debug build\n";
    std::cout << "  --release\t\tCreates a release build\n";
    std::cout << "  --stdlib\t\t\tsets the path for the standard library\n";
    std::cout << "  --ggdb\t\t\tgenerates gdb compatible debug symbols\n";
    std::cout << "  --output\t\tsets the output / build directory\n";
    std::cout << "  --dump-ast\t\tDumps the AST to the standard output\n";
    std::cout << "  --llvm-ir\t\tOutputs the LLVM-IR to the standard error output\n";
    std::cout << "  -I<path>\t\tAdds an include directory\n";
    std::cout << "  -L<path>\t\tAdds a library directory\n";
    std::cout << "  --fuse-ld=<ld>\t\tUses the specified linker instead of the default system linker\n";
    std::cout << "  --help\t\tOutputs the program help\n";
    std::cout << "  --version\t\tPrints the current version of the compiler\n";
}

int main(int args, char **argv) {
    std::vector<std::string> argList;
    for (int i = 0; i < args; i++) {
        argList.emplace_back(argv[i]);
    }

    auto program = argList[0];

    if (argList.size() == 2) {
        if (argList[1] == "--version"sv || argList[1] == "-v"sv) {
            // std::cout << "Version: " << WIRTHX_VERSION_MAJOR << "." << WIRTHX_VERSION_MINOR << "."
            //     << WIRTHX_VERSION_PATCH << "\n";
            return 0;
        }
        if (argList[1] == "--help"sv || argList[1] == "-h"sv) {
            printHelp(program);
            return 0;
        }
    }
    compiler::CompilerOptions options = compiler::parseCompilerOptions(argList);

    std::filesystem::path programPath(program);
    programPath = absolute(programPath);
    options.stdlibDirectories.insert(programPath.parent_path() / "stdlib");
    if (argList.empty()) {
        std::cerr << "input file is missing\n";
        printHelp(program);
        return 1;
    }
    std::filesystem::path file_path(argList[0]);
    file_path = absolute(file_path);
    if (!std::filesystem::exists(file_path)) {
        std::cerr << "the first argument is not a valid input file\n";
        return 1;
    }
    options.stdlibDirectories.insert(file_path.parent_path() / "stdlib");
    options.stdlibDirectories.insert(file_path.parent_path());
    const env::Environment env = env::buildEnvironment();
    modules::ModuleCache moduleCache(true);
    if (!compiler::parse_and_compile(options, env, moduleCache, file_path, std::cerr, std::cout))
        return 1;


    return 0;
}
