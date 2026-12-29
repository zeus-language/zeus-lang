#include <algorithm>

#include "lexer/Lexer.h"
#include <gtest/gtest.h>
#include <magic_enum/magic_enum.hpp>

#include "ast/VariableAccess.h"

using namespace std::literals;

static SourceLocation source{
    .filename = "dummy.zeus",
    .source = std::make_shared<std::string>(""),
    .byte_offset = 0,
    .num_bytes = 1

};

TEST(Markdown, ConvertSimpleDocComment) {
    Token dummyToken("dummy", Token::IDENTIFIER, source);
    ast::VariableAccess var(dummyToken);
    Token blockComment(R"(/**
* this is my text
*/)", Token::BLOCK_COMMENT, source);
    var.setBlockCommentToken(blockComment);
    EXPECT_EQ(var.blockCommentMarkdown().value(), "this is my text");
}

TEST(Markdown, ConvertDocCommentWithArgs) {
    Token dummyToken("dummy", Token::IDENTIFIER, source);
    ast::VariableAccess var(dummyToken);
    Token blockComment(R"(/**
* this is my text
*
* @param bla asdasdasd
* @return aasdasdasd
*/)", Token::BLOCK_COMMENT, source);
    var.setBlockCommentToken(blockComment);
    EXPECT_EQ(var.blockCommentMarkdown().value(), R"(this is my text

**@param** bla asdasdasd

**@return** aasdasdasd)");
}


TEST(Markdown, ConvertDocCommentWithCode) {
    Token dummyToken("dummy", Token::IDENTIFIER, source);
    ast::VariableAccess var(dummyToken);
    Token blockComment(R"(/**
* this is my text
* ```
* let x = test.bla();
* ```
*
* @param bla asdasdasd
* @return aasdasdasd
*/)", Token::BLOCK_COMMENT, source);
    var.setBlockCommentToken(blockComment);
    EXPECT_EQ(var.blockCommentMarkdown().value(), R"(this is my text
```
let x = test.bla();
```

**@param** bla asdasdasd

**@return** aasdasdasd)");
}
