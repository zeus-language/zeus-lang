#include "compiler/Compiler.h"
#include <algorithm>
#include <fstream>
#include <gtest/gtest.h>
#include <iostream>
#include <string>


using namespace std::literals;
static modules::ModuleCache moduleCache = modules::ModuleCache(true);
static env::Environment environment = env::buildEnvironment();


class DumpAstTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

static std::string replaceOSType(std::string input) {
#if defined(_WIN32) || defined(_WIN64)
    std::string targetOS = "WINDOWS";
    std::string sourceOS = "LINUX";
    while (input.find(sourceOS) != std::string::npos)
        input = input.replace(input.find(sourceOS), sourceOS.size(), targetOS);
#endif
    return input;
}


TEST_P(DumpAstTest, TestNoError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "testfiles";
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".ast");
    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");

    options.buildMode = compiler::BuildMode::Release;

    options.runProgram = true;
    options.checkUsage = false;
    options.parseComments = true;
    options.outputDirectory = std::filesystem::current_path();
    compiler::parse_and_dump_ast(options, environment, moduleCache, input_path, ostream, erstream);

    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;
    std::string result = ostream.str();
    result.erase(std::ranges::remove(result, '\r').begin(), result.end());

    if (!result.contains("UnknownNode")) {
        std::filesystem::path test = "/home/stefan/projects/zeus-lang/compiler/tests" / output_path;
        std::ofstream out(test);
        std::string placeholder = "FILENAME";
        std::string output = result;
        std::string path = input_path.string();
        while (output.find(path) != std::string::npos)
            output = output.replace(output.find(path), path.size(), placeholder);
        out << output;
        out.close();
    }

    file.open(output_path, std::ios::in);
    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path);
        FAIL();
    }


    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string placeholder = "FILENAME";
    while (expected.find(placeholder) != std::string::npos)
        expected = expected.replace(expected.find(placeholder), placeholder.size(), input_path.string());
    expected = replaceOSType(expected);
    if (expected != result) {
        std::cout << "current path" << std::filesystem::current_path();
        std::cout << "expected: " << expected;
        std::cout << ostream.str() << "\n";
    }

    ASSERT_EQ(erstream.str(), "");
    ASSERT_EQ(result, expected);
    ASSERT_GT(ostream.str().size(), 0);
}

INSTANTIATE_TEST_SUITE_P(DumpAstTest, DumpAstTest,
                         testing::Values("helloworld","math","functions","conditions","whileloop","forloop","arraytest",
                             "usemath","chararray","mixedtypes","structtest","nestedstructs","uselibc","nestedloops",
                             "strings","matchint","simpleenums","structmethod","arraylist","functionoverloading",
                             "functionpointer","externannotation","stringslice", "convert2string","convertfromstring",
                             "operator_overloading","comparestring","stringinterpolation","global_constants",
                             "global_var","new-string","var-type-infer","alternative-number-repr","lambda-expression",
                             "lambda-infer-expression","interface-single","interface-multiple","simple-union",
                             "shorthand_operators_int","shorthand_operators_double","arrayslices","pointer_array",
                             "nested-defer","numbersuffix","optionals","results","multi_results","option_unwrap",
                             "multilist","struct_multiparam_generic","optionals_match_alternative","struct-inner-slice",
                             "infered-fn-return","array_of_cstr","array_of_slice","array_of_struct", "not-expression"
                         ));
