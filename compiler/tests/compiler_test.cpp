#include "compiler/Compiler.h"
#include <algorithm>
#include <fstream>
#include <gtest/gtest.h>
#include <iostream>
#include <string>


using namespace std::literals;
static modules::ModuleCache moduleCache = modules::ModuleCache(true);
static env::Environment environment = env::buildEnvironment();

class CompilerTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

class CompilerIOTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

class ProjectEulerTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};


class CompilerTestError : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

class CompilerTestWarning : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

class ArithmethicTestError : public testing::TestWithParam<std::string> {
};

class PanicTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};

class EncodingTest : public testing::TestWithParam<std::string> {
protected:
public:
    static void SetUpTestSuite() {
    }
};


TEST_P(CompilerTest, TestNoError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "testfiles";
    auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");
    std::cerr << "current path" << std::filesystem::current_path();

    if (!std::filesystem::exists(input_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(input_path);
    if (!std::filesystem::exists(output_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(output_path);
    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");

    options.runProgram = true;
    options.buildMode = compiler::BuildMode::Debug;
    options.outputDirectory = std::filesystem::current_path();
    options.checkUsage = false;
    options.parseComments = true;
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);


    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

    file.open(output_path, std::ios::in);

    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path);
        FAIL();
    }
    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string result = ostream.str();

    result.erase(std::ranges::remove(result, '\r').begin(), result.end());


    ASSERT_EQ(erstream.str(), "");
    ASSERT_EQ(result, expected);
    ASSERT_TRUE(isOk);
}

TEST_P(CompilerIOTest, TestReadFileNoError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "testfiles";
    auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");
    std::cerr << "current path" << std::filesystem::current_path();

    if (!std::filesystem::exists(input_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(input_path);
    if (!std::filesystem::exists(output_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(output_path);
    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.stdlibDirectories.insert(base_path);
    moduleCache.clear();

    options.runProgram = true;
    options.checkUsage = false;
    options.runArguments.push_back(output_path.string());
    options.buildMode = compiler::BuildMode::Debug;
    options.outputDirectory = std::filesystem::current_path();

    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_TRUE(isOk);


    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

    file.open(output_path, std::ios::in);

    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path);
        FAIL();
    }
    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string result = ostream.str();

    result.erase(std::ranges::remove(result, '\r').begin(), result.end());


    ASSERT_EQ(erstream.str(), "");
    ASSERT_EQ(result, expected);
}

TEST_P(ProjectEulerTest, TestNoError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "projecteuler";
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");
    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");

    options.buildMode = compiler::BuildMode::Release;

    options.runProgram = true;
    options.outputDirectory = std::filesystem::current_path();
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_TRUE(isOk);
    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;


    file.open(output_path, std::ios::in);

    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path);
        FAIL();
    }
    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string result = ostream.str();
    result.erase(std::ranges::remove(result, '\r').begin(), result.end());
    std::cout << "current path" << std::filesystem::current_path();
    std::cout << "expected: " << expected;
    std::cout << ostream.str() << "\n";
    ASSERT_EQ(erstream.str(), "");
    ASSERT_EQ(result, expected);
    ASSERT_GT(ostream.str().size(), 0);
}

//
TEST_P(CompilerTestError, CompilerTestWithError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "errortests";
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");

    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.stdlibDirectories.insert(base_path);
    options.colorOutput = false;
    options.checkUsage = false;
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_FALSE(isOk);
    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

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
    std::cout << "expected: " << expected;
    std::cout << ostream.str() << "\n";
    ASSERT_EQ(erstream.str(), expected);
    ASSERT_EQ(ostream.str(), "");
}

TEST_P(CompilerTestWarning, CompilerTestWithWarning) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "warntests";
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");

    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.stdlibDirectories.insert(base_path);
    options.colorOutput = false;
    compiler::parse_and_typecheck(options, environment, moduleCache, input_path, erstream);

    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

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
    std::cout << "expected: " << expected;
    ASSERT_EQ(erstream.str(), expected);
}

TEST_P(ArithmethicTestError, ArithmethicErrorTests) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "errortests";
    base_path /= "arithmetic";
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");

    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.stdlibDirectories.insert(base_path);
    options.colorOutput = false;
    options.checkUsage = false;
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_FALSE(isOk);

    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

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
    std::cout << "expected: " << expected;
    std::cout << ostream.str() << "\n";
    ASSERT_EQ(erstream.str(), expected);
    ASSERT_EQ(ostream.str(), "");
}

//
TEST_P(PanicTest, PanicTest) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "testfiles";
    base_path /= "panic"s;
    const auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");

    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.stdlibDirectories.insert(base_path);
    options.colorOutput = false;
    options.runProgram = true;
    options.outputDirectory = std::filesystem::current_path();
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_FALSE(isOk);

    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

    file.open(output_path, std::ios::in);

    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path) << "\n";
        FAIL();
    }
    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string result = ostream.str();

    std::string placeholder = "FILENAME";
    while (expected.find(placeholder) != std::string::npos)
        expected = expected.replace(expected.find(placeholder), placeholder.size(), input_path.string());

    result.erase(std::ranges::remove(result, '\r').begin(), result.end());

    if (result != expected) {
        std::cout << "expected: " << expected;
        std::cout << result << "\n";
    }


    ASSERT_EQ(result, expected);
    ASSERT_EQ(erstream.str(), "program could not be executed!\n");
}

TEST_P(EncodingTest, TestNoError) {
    // Inside a test, access the test parameter with the GetParam() method
    // of the TestWithParam<T> class:
    std::filesystem::path base_path = "testfiles";
    base_path /= "encoding";
    auto &name = GetParam();
    std::filesystem::path input_path = base_path / (name + ".zeus");
    std::filesystem::path output_path = base_path / (name + ".txt");
    std::cerr << "current path" << std::filesystem::current_path();

    if (!std::filesystem::exists(input_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(input_path);
    if (!std::filesystem::exists(output_path))
        std::cerr << "absolute input path: " << std::filesystem::absolute(output_path);
    ASSERT_TRUE(std::filesystem::exists(input_path));
    ASSERT_TRUE(std::filesystem::exists(output_path));
    std::stringstream ostream;
    std::stringstream erstream;
    compiler::CompilerOptions options;
    options.stdlibDirectories.insert("stdlib");
    options.runProgram = true;
    options.buildMode = compiler::BuildMode::Debug;
    options.outputDirectory = std::filesystem::current_path();
    bool isOk = compiler::parse_and_compile(options, environment, moduleCache, input_path, erstream, ostream);
    ASSERT_TRUE(isOk);

    std::ifstream file;
    std::istringstream is;
    std::string s;
    std::string group;

    file.open(output_path, std::ios::in);

    if (!file.is_open()) {
        std::cerr << input_path.string() << "\n";
        std::cerr << std::filesystem::absolute(input_path);
        FAIL();
    }
    std::stringstream buffer;
    buffer << file.rdbuf();
    auto expected = buffer.str();
    std::string result = ostream.str();

    result.erase(std::ranges::remove(result, '\r').begin(), result.end());


    ASSERT_EQ(erstream.str(), "");
    ASSERT_EQ(result, expected);
}


INSTANTIATE_TEST_SUITE_P(CompilerTestNoError, CompilerTest,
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
INSTANTIATE_TEST_SUITE_P(TestReadFileNoError, CompilerIOTest,
                         testing::Values("readfile"));


INSTANTIATE_TEST_SUITE_P(CompilerTestWithError, CompilerTestError,
                         testing::Values("returntype","constmodification","typeerror_operator","unclosed_string",
                             "temp_reference","global_mut_slice","nested_returns","assign-float-to-double",
                             "private_fields","private_function",
                             "fail-decl-in-blocks","defer-noarg",
                             "function-arg-mut","method-arg-mut","method-self-mut","type-not-infered",
                             "try-infer-void-return","keyword-as-identifier","array-assign-immutable",
                             "interpolation-utf8-error","unimplemented-interface","interface-by-value",
                             "nonexaustive-enum-match","nonexaustive-enum-match2","union-tuple-type",
                             "union-struct-type", "struct-init-error","invalid_result","option_invalidtype"
                         ));
INSTANTIATE_TEST_SUITE_P(CompilerTestWithWarning, CompilerTestWarning,
                         testing::Values("unused-variable","unused-function", "unused-method"
                         ));
INSTANTIATE_TEST_SUITE_P(ArithmeticErrorTests, ArithmethicTestError,
                         testing::Values( "arithmetic-bitwise-and-float",
                             "arithmetic-bitwise-not-float",
                             "arithmetic-bitwise-or-string",
                             "arithmetic-bitwise-xor-string",
                             "arithmetic-compound-expression-mismatch",
                             "arithmetic-divide-string-compound",
                             "arithmetic-divide-string",
                             "arithmetic-division-by-zero",
                             "arithmetic-inc-double",
                             "arithmetic-immutinc-int",
                             "arithmetic-incomplete-and",
                             "arithmetic-incomplete-div",
                             "arithmetic-incomplete-lshift",
                             "arithmetic-incomplete-mod",
                             "arithmetic-incomplete-mul",
                             "arithmetic-incomplete-or",
                             "arithmetic-incomplete-plus",
                             "arithmetic-incomplete-rshift",
                             "arithmetic-incomplete-sub",
                             "arithmetic-incomplete-xor",
                             "arithmetic-leading-bitnot",
                             "arithmetic-leading-minus",
                             "arithmetic-leading-plus",
                             "arithmetic-left-shift-string",
                             "arithmetic-modulo-float-float",
                             "arithmetic-modulo-float",
                             "arithmetic-multiply-incompatible-types",
                             "arithmetic-right-shift-float",
                             "arithmetic-string-plus-number",
                             "arithmetic-subtract-string",
                             "arithmetic-unary-minus-string",
                             "arithmetic-undefined-variable"
                         ));
//
INSTANTIATE_TEST_SUITE_P(ProjectEuler, ProjectEulerTest,
                         testing::Values("problem1","problem2", "problem3"));
//
INSTANTIATE_TEST_SUITE_P(PanicTest, PanicTest,
                         testing::Values("runtime-slice-range-error","runtime-slice-range-set-error"));
INSTANTIATE_TEST_SUITE_P(EncodingTest, EncodingTest,
                         testing::Values("helloworld-cn",
                             "test-escape-chars",
                             "utf8-ascii",
                             "utf8-comprehensive",
                             "utf8-concat",
                             "utf8-emoji",
                             "utf8-empty",
                             "utf8-indexing",
                             "utf8-iterate",
                             "utf8-length-verify",
                             "utf8-loop",
                             "utf8-mixed",
                             "utf8-simple",
                             "utf8-threebyte",
                             "utf8-twobyte"));
