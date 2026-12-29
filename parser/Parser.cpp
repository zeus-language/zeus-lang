#include "parser/Parser.h"

#include <cassert>
#include <iomanip>
#include <utility>

#include "ast/RawAnnotation.h"
#include "ast/ArrayAccess.h"
#include "ast/ArrayAssignment.h"
#include "ast/ArrayInitializer.h"
#include "ast/ArrayRepeatInitializer.h"
#include "ast/BinaryAssignmentExpression.h"
#include "ast/BinaryExpression.h"
#include "ast/BreakStatement.h"
#include "ast/Comparison.h"
#include "ast/ContinueStatement.h"
#include "ast/DeferStatement.h"
#include "ast/DerefNode.h"
#include "ast/DestructureStruct.h"
#include "ast/DestructureTuple.h"
#include "ast/EnumAccess.h"
#include "ast/EnumDeclaration.h"
#include "ast/EnumValue.h"
#include "ast/ExternFunctionDefinition.h"
#include "ast/FieldAccess.h"
#include "ast/FieldAssignment.h"
#include "ast/ForLoop.h"
#include "ast/FunctionCallNode.h"
#include "ast/FunctionDefinition.h"
#include "ast/FunctionSignature.h"
#include "ast/IfCondition.h"
#include "ast/IfMacro.h"
#include "ast/InterfaceDeclaration.h"
#include "ast/InterpolatedString.h"
#include "ast/LambdaExpression.h"
#include "ast/LogicalExpression.h"
#include "ast/MatchExpression.h"
#include "ast/MethodCallNode.h"
#include "ast/NumberConstant.h"
#include "ast/RangeExpression.h"
#include "ast/RawStringConstant.h"
#include "ast/ReferenceAccess.h"
#include "ast/ReturnStatement.h"
#include "ast/StringConstant.h"
#include "ast/StructDeclaration.h"
#include "ast/StructInitialization.h"
#include "ast/TypeCast.h"
#include "ast/TypeDefinition.h"
#include "ast/UnionDeclaration.h"
#include "ast/UseModule.h"
#include "ast/VariableAccess.h"
#include "ast/VariableAssignment.h"
#include "ast/VariableDeclaration.h"
#include "ast/WhileLoop.h"
#include "magic_enum/magic_enum.hpp"

namespace parser {
    std::string outputTypeString(OutputType outputType) {
        switch (outputType) {
            case OutputType::ERROR:
                return "error";
            case OutputType::WARN:
                return "warn";
            case OutputType::HINT:
                return "info";
        }
        assert(false && "Unknown output type");
        return "unknown";
    }

    Color::Modifier outputTypeToColor(OutputType outputType) {
        switch (outputType) {
            case OutputType::ERROR:
                return Color::FG_RED;
            case OutputType::WARN:
                return Color::FG_GREEN;
            case OutputType::HINT:
                return Color::FG_BLUE;
        }
        assert(false && "Unknown output type");
        return Color::FG_DEFAULT;
    }

    void ParserMessasge::msg(std::ostream &ostream, const bool printColor, bool withDetails) const {
        if (printColor)
            ostream << token.source_location.filename << ":" << token.source_location.row << ":" << token.
                    source_location.unicode_col() << ": "
                    << outputTypeToColor(outputType) << outputTypeString(outputType) << Color::Modifier(
                        Color::FG_DEFAULT)
                    << ": " << message << "\n";
        else
            ostream << token.source_location.filename << ":" << token.source_location.row << ":" << token.
                    source_location.unicode_col() << ": "
                    << outputTypeString(outputType) << ": " << message << "\n";

        if (withDetails) {
            ostream << token.source_location.sourceline() << "\n";
            const size_t startOffset = count_unicode_characters(*token.source_location.source,
                                                                token.source_location.lineStart(),
                                                                token.source_location.byte_offset - token.
                                                                source_location.lineStart()) + 1;
            const size_t endOffset = std::min(token.source_location.unicode_length(),
                                              token.source_location.lineEnd() - token.source_location.byte_offset);

            ostream << std::setw(static_cast<int>(startOffset)) << std::setfill(' ') << '^' << std::setw(
                        static_cast<int>(endOffset)) <<
                    std::setfill('-') << "\n";
        }
    }

    class Parser {
        size_t m_current = 0;
        std::vector<Token> m_tokens;
        std::vector<ParserMessasge> m_messages;
        std::vector<std::shared_ptr<ast::RawAnnotation> > m_pendingAnnotations;
        size_t m_currentTempVarIndex = 0;

    public:
        explicit Parser(std::vector<Token> tokens) : m_tokens(std::move(tokens)) {
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseNumber() {
            if (!canConsume(Token::NUMBER)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::NUMBER);
            if (numberToken.lexical().find('.') != std::string::npos) {
                return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::DOUBLE);
            } else {
                return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::INTEGER);
            }
            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseTypedNumber() {
            if (!canConsume(Token::NUMBER_WITH_SUFFIX)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::NUMBER_WITH_SUFFIX);
            auto posU = numberToken.lexical().find('u');
            auto posI = numberToken.lexical().find('i');
            size_t position = posI;
            if (posU != std::string::npos) {
                position = posU;
            }
            auto namespaceElements = std::vector<Token>{};
            auto location = numberToken.source_location;
            location.byte_offset += position;
            location.num_bytes -= position;
            auto typeToken = Token(Token::Type::IDENTIFIER, location);
            auto genericParams = std::vector<std::shared_ptr<ast::RawType> >{};
            auto rawType = std::make_shared<ast::RawType>(typeToken, namespaceElements, ast::TypeModifier::NONE,
                                                          genericParams);
            return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::INTEGER, rawType);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseHexNumber() {
            if (!canConsume(Token::HEX_NUMBER)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::HEX_NUMBER);
            return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::HEX_NUMBER);

            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseOctNumber() {
            if (!canConsume(Token::OCT_NUMBER)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::OCT_NUMBER);
            return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::OCT_NUMBER);

            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseBinNumber() {
            if (!canConsume(Token::BIN_NUMBER)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::BIN_NUMBER);
            return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::BIN_NUMBER);

            return std::nullopt;
        }


        std::optional<std::shared_ptr<ast::ASTNode> > parseFloatNumber() {
            if (!canConsume(Token::FLOAT_NUMBER)) {
                return std::nullopt;
            }
            Token numberToken = current();
            consume(Token::FLOAT_NUMBER);
            return std::make_shared<ast::NumberConstant>(numberToken, ast::NumberType::FLOAT);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseChar() {
            if (!canConsume(Token::CHAR)) {
                return std::nullopt;
            }
            Token charToken = current();
            consume(Token::CHAR);
            return std::make_shared<ast::NumberConstant>(charToken, ast::NumberType::CHAR);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseBoolean() {
            if (!canConsumeKeyWord("true") && !canConsumeKeyWord("false")) {
                return std::nullopt;
            }
            Token boolToken = current();
            consume(Token::KEYWORD);
            return std::make_shared<ast::NumberConstant>(boolToken, ast::NumberType::BOOLEAN);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseRawString() {
            Token stringToken = current();
            if (tryConsume(Token::UNCLOSED_RAW_STRING)) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = stringToken,
                    .message = "The raw string literal is not closed. Expected closing '\"' character.",
                });
                return std::nullopt;
            }
            if (!canConsume(Token::RAW_STRING)) {
                return std::nullopt;
            }
            consume(Token::RAW_STRING);
            return std::make_shared<ast::RawStringConstant>(stringToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseString() {
            Token stringToken = current();
            if (tryConsume(Token::UNCLOSED_STRING)) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = stringToken,
                    .message = "The string literal is not closed. Expected closing '\"' character.",
                });
                return std::nullopt;
            }

            if (!canConsume(Token::STRING)) {
                return std::nullopt;
            }
            consume(Token::STRING);
            return std::make_shared<ast::StringConstant>(stringToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseInterpolatedString() {
            if (!canConsume(Token::INTERPOLATED_STRING)) {
                return std::nullopt;
            }
            Token stringToken = current();
            consume(Token::INTERPOLATED_STRING);
            std::vector<std::shared_ptr<ast::ASTNode> > parts;
            auto tempVarName = "temp" + std::to_string(m_currentTempVarIndex++);
            const auto tempToken = Token(tempVarName, Token::IDENTIFIER, stringToken.source_location);
            const auto typeToken = Token("string", Token::IDENTIFIER, stringToken.source_location);
            bool constant = false;
            std::vector<std::shared_ptr<ast::RawType> > genericParams;
            auto type = std::make_shared<ast::RawType>(typeToken, std::vector<Token>{}, ast::TypeModifier::NONE,
                                                       genericParams);
            auto tempString = std::make_shared<ast::VariableDeclaration>(tempToken, type,
                                                                         constant, std::nullopt);
            auto nodes = std::vector<std::shared_ptr<ast::ASTNode> >();
            nodes.push_back(tempString); {
                auto stringConstant = std::make_shared<ast::StringConstant>(stringToken);
                auto args = std::vector<std::shared_ptr<ast::ASTNode> >();
                args.push_back(stringConstant);
                Token appendToken = Token("append", Token::IDENTIFIER, stringToken.source_location);
                auto accessNode = std::make_shared<ast::VariableAccess>(tempToken);
                auto instanceNode = std::make_shared<ast::ReferenceAccess>(accessNode->expressionToken(),
                                                                           accessNode);
                nodes.push_back(
                    std::make_shared<ast::MethodCallNode>(appendToken, instanceNode,
                                                          args));
            }
            // add destroy call
            {
                auto args = std::vector<std::shared_ptr<ast::ASTNode> >();
                Token destroyToken = Token("destroy", Token::IDENTIFIER, stringToken.source_location);
                auto accessNode = std::make_shared<ast::VariableAccess>(tempToken);
                auto instanceNode = std::make_shared<ast::ReferenceAccess>(accessNode->expressionToken(),
                                                                           accessNode);
                auto destroyCallNode = std::make_shared<ast::MethodCallNode>(
                    destroyToken, instanceNode,
                    args);

                nodes.push_back(
                    std::make_shared<ast::DeferStatement>(stringToken, destroyCallNode)
                );
            }
            while (canConsume(Token::INTERPOLATION_START) || canConsume(Token::INTERPOLATED_STRING)) {
                const auto partToken = current();

                if (tryConsume(Token::INTERPOLATED_STRING)) {
                    auto stringConstant = std::make_shared<ast::StringConstant>(partToken);
                    auto args = std::vector<std::shared_ptr<ast::ASTNode> >();
                    args.push_back(stringConstant);
                    const auto appendToken = Token("append", Token::IDENTIFIER, stringToken.source_location);
                    auto accessNode = std::make_shared<ast::VariableAccess>(tempToken);
                    auto instanceNode = std::make_shared<ast::ReferenceAccess>(accessNode->expressionToken(),
                                                                               accessNode);
                    nodes.push_back(
                        std::make_shared<ast::MethodCallNode>(appendToken, instanceNode,
                                                              args));
                } else if (tryConsume(Token::INTERPOLATION_START)) {
                    if (auto expr = parseExpression(true)) {
                        auto args = std::vector<std::shared_ptr<ast::ASTNode> >();
                        args.push_back(std::move(expr.value()));
                        const auto appendToken = Token("append", Token::IDENTIFIER, stringToken.source_location);

                        auto accessNode = std::make_shared<ast::VariableAccess>(tempToken);
                        auto instanceNode = std::make_shared<ast::ReferenceAccess>(accessNode->expressionToken(),
                            accessNode);
                        nodes.push_back(
                            std::make_shared<ast::MethodCallNode>(appendToken, instanceNode,
                                                                  args));
                    }
                    consume(Token::INTERPOLATION_END);
                } else {
                    m_messages.push_back(ParserMessasge{
                        .outputType = OutputType::ERROR,
                        .token = current(),
                        .message = "expected expression or string part in interpolated string",
                    });
                    return std::nullopt;
                }
            }

            const auto token = Token(tempVarName, Token::IDENTIFIER, stringToken.source_location);
            return std::make_shared<
                ast::InterpolatedString>(token, std::make_shared<ast::VariableAccess>(token), nodes);
        }

        std::optional<std::shared_ptr<ast::ReturnStatement> > parseReturnStatement() {
            if (!canConsumeKeyWord("return"))
                return std::nullopt;
            auto returnToken = current();
            consumeKeyWord("return");

            const auto returnValue = parseExpression(true);
            return std::make_shared<ast::ReturnStatement>(returnToken, returnValue.value_or(nullptr));
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseArrayInitializer(bool allowInit) {
            if (!canConsume(Token::LEFT_SQUAR) || !allowInit) {
                return std::nullopt;
            }
            Token startToken = current();
            consume(Token::LEFT_SQUAR);
            std::vector<std::shared_ptr<ast::ASTNode> > elements;
            while (!canConsume(Token::RIGHT_SQUAR) && !canConsume(Token::END_OF_FILE)) {
                if (auto element = parseExpression(true)) {
                    elements.push_back(std::move(element.value()));
                }
                if (canConsume(Token::COMMA)) {
                    consume(Token::COMMA);
                } else if (canConsume(Token::SEMICOLON)) {
                    consume(Token::SEMICOLON);
                    auto repeatCountNode = parseExpression(true);
                    if (!repeatCountNode) {
                        m_messages.push_back(ParserMessasge{
                            .outputType = OutputType::ERROR,
                            .token = current(),
                            .message = "expected expression for array initializer repeat count",
                        });
                        return std::nullopt;
                    }
                    if (!canConsume(Token::RIGHT_SQUAR)) {
                        m_messages.push_back(ParserMessasge{
                            .outputType = OutputType::ERROR,
                            .token = current(),
                            .message = "expected ']' at the end of array initializer",
                        });
                        return std::nullopt;
                    }
                    consume(Token::RIGHT_SQUAR);
                    return std::make_shared<ast::ArrayRepeatInitializer>(
                        startToken,
                        std::move(elements.back()),
                        std::move(repeatCountNode.value())
                    );
                } else {
                    break;
                }
            }
            if (!canConsume(Token::RIGHT_SQUAR)) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected ']' at the end of array initializer",
                });
                return std::nullopt;
            }
            consume(Token::RIGHT_SQUAR);
            return std::make_shared<ast::ArrayInitializer>(startToken, elements);
        }

        [[nodiscard]] bool canParseTypeCast() const {
            return canConsumeKeyWord("as");
        }

        std::optional<std::shared_ptr<ast::ASTNode> > tryParseTypeCast(
            std::optional<std::shared_ptr<ast::ASTNode> > value) {
            if (!canParseTypeCast()) {
                return value;
            }
            Token &asToken = current();
            consumeKeyWord("as");
            auto rawType = parseRawType();
            if (!rawType) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected type name after 'as' for type cast",
                });
                return value;
            }

            return std::make_shared<ast::TypeCast>(asToken, std::move(rawType.value()), std::move(value.value()));
        }

        [[nodiscard]] bool isStructInitializationAhead() const {
            int lookaheadIndex = 0;
            if (!canConsume(Token::IDENTIFIER)) {
                return false;
            }
            lookaheadIndex++;
            while (canConsume(Token::NS_SEPARATOR, lookaheadIndex)) {
                lookaheadIndex++;
                if (!canConsume(Token::IDENTIFIER, lookaheadIndex)) {
                    return false;
                }
                lookaheadIndex++;
            }

            if (canConsume(Token::LESS, lookaheadIndex)) {
                lookaheadIndex++;
                // Skip generic parameters
                while (canConsume(Token::IDENTIFIER, lookaheadIndex) || canConsume(Token::COMMA, lookaheadIndex)) {
                    lookaheadIndex++;
                }
                if (!canConsume(Token::GREATER, lookaheadIndex)) {
                    return false;
                }
                lookaheadIndex++;
            }
            return canConsume(Token::OPEN_BRACE, lookaheadIndex);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseStructInitialization(bool allowInit) {
            if (!isStructInitializationAhead() || !allowInit) {
                return std::nullopt;
            }

            std::optional<Token> unionName = current();
            auto structNameToken = current();

            consume(Token::IDENTIFIER);
            if (tryConsume(Token::NS_SEPARATOR)) {
                structNameToken = current();
                consume(Token::IDENTIFIER);
            } else {
                unionName = std::nullopt;
            }


            std::vector<std::shared_ptr<ast::RawType> > genericParams;
            if (tryConsume(Token::LESS)) {
                while (auto subType = parseRawType()) {
                    genericParams.push_back(subType.value());
                    if (!tryConsume(Token::COMMA))
                        break;
                }

                if (!canConsume(Token::GREATER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected '>' to close generic struct initialization!"
                    });
                    return std::nullopt;
                }
                consume(Token::GREATER);
            }

            consume(Token::OPEN_BRACE);
            std::vector<ast::StructInitField> fields;
            while (!canConsume(Token::CLOSE_BRACE) && !canConsume(Token::END_OF_FILE)) {
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .outputType = OutputType::ERROR,
                        .token = current(),
                        .message = "expected field name in struct initialization",
                    });
                }
                const auto &fieldNameToken = current();
                consume(Token::IDENTIFIER);
                if (!canConsume(Token::COLON)) {
                    m_messages.push_back(ParserMessasge{
                        .outputType = OutputType::ERROR,
                        .token = current(),
                        .message = "expected ':' after field name in struct initialization",
                    });
                }
                consume(Token::COLON);
                auto fieldValue = parseExpression(false);
                if (!fieldValue) {
                    m_messages.push_back(ParserMessasge{
                        .outputType = OutputType::ERROR,
                        .token = current(),
                        .message = "expected expression for field value in struct initialization",
                    });
                    return std::nullopt;
                }
                fields.push_back(ast::StructInitField{
                    .name = fieldNameToken,
                    .value = std::move(fieldValue.value()),
                });
                if (!canConsume(Token::COMMA)) {
                    break;
                }
                tryConsume(Token::COMMA);
            }
            consume(Token::CLOSE_BRACE);
            auto rawType = std::make_shared<ast::RawType>(
                structNameToken, std::vector<Token>{}, ast::TypeModifier::NONE, genericParams);
            return std::make_shared<ast::StructInitialization>(structNameToken, rawType, fields, unionName);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseReferenceAccess() {
            if (!canConsume(Token::AND)) {
                return std::nullopt;
            }
            consume(Token::AND);
            auto refNode = tryParseToken(false);
            if (!refNode) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected expression after '&' for reference access",
                });
                return std::nullopt;
            }


            return std::make_shared<ast::ReferenceAccess>(refNode.value()->expressionToken(),
                                                          std::move(refNode.value()));
        }

        [[nodiscard]] bool canParseRange() const {
            return canConsume(Token::RANGE);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseRange(std::optional<std::shared_ptr<ast::ASTNode> > lhs) {
            if (!canParseRange() && !lhs) {
                return std::nullopt;
            }
            auto startToken = lhs.value()->expressionToken();
            auto startExpr = lhs;
            if (!startExpr) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected expression before '..' for range",
                });
                return std::nullopt;
            }
            consume(Token::RANGE);
            auto inclusive = tryConsume(Token::EQUAL);
            auto endExpr = parseExpression(false);
            if (!endExpr) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected expression after '..' for range",
                });
                return std::nullopt;
            }
            return std::make_shared<ast::RangeExpression>(startToken, std::move(startExpr.value()),
                                                          std::move(endExpr.value()), inclusive);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseEnumAccess() {
            if (!canConsume(Token::IDENTIFIER) or !canConsume(Token::NS_SEPARATOR, 1) or !canConsume(
                    Token::IDENTIFIER, 2)) {
                return std::nullopt;
            }
            Token enumNameToken = current();
            consume(Token::IDENTIFIER);
            consume(Token::NS_SEPARATOR);
            Token variantNameToken = current();
            consume(Token::IDENTIFIER);
            return std::make_shared<ast::EnumAccess>(enumNameToken, variantNameToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseEnumValue() {
            if (!canConsume(Token::IDENTIFIER) or !canConsume(Token::NS_SEPARATOR, 1) or !canConsume(
                    Token::IDENTIFIER, 2)) {
                return std::nullopt;
            }
            Token enumNameToken = current();
            consume(Token::IDENTIFIER);
            consume(Token::NS_SEPARATOR);
            Token variantNameToken = current();
            consume(Token::IDENTIFIER);
            return std::make_shared<ast::EnumValue>(enumNameToken, variantNameToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseNull() {
            if (!canConsumeKeyWord("null")) {
                return std::nullopt;
            }
            Token nullToken = current();
            consumeKeyWord("null");
            return std::make_shared<ast::NumberConstant>(nullToken, ast::NumberType::NULLPTR);
        }


        std::optional<std::shared_ptr<ast::ASTNode> > tryParseToken(bool allowInit = false) {
            std::optional<std::shared_ptr<ast::ASTNode> > result = std::nullopt;

            if (auto number = parseNumber()) {
                result = std::move(number.value());
            } else if (auto typedNumber = parseTypedNumber()) {
                result = std::move(typedNumber.value());
            } else if (auto octNumber = parseOctNumber()) {
                result = std::move(octNumber.value());
            } else if (auto hexNumber = parseHexNumber()) {
                result = std::move(hexNumber.value());
            } else if (auto binNumber = parseBinNumber()) {
                result = std::move(binNumber.value());
            } else if (auto floatNumber = parseFloatNumber()) {
                result = std::move(floatNumber.value());
            } else if (auto string = parseString()) {
                result = std::move(string.value());
            } else if (auto interpolatedString = parseInterpolatedString()) {
                result = std::move(interpolatedString.value());
            } else if (auto rawString = parseRawString()) {
                result = std::move(rawString.value());
            } else if (auto character = parseChar()) {
                result = std::move(character.value());
            } else if (auto boolean = parseBoolean()) {
                result = std::move(boolean.value());
            } else if (auto nullPointer = parseNull()) {
                result = std::move(nullPointer.value());
            } else if (auto functionCall = parseFunctionCall()) {
                result = std::move(functionCall.value());
            } else if (auto structInitilization = parseStructInitialization(allowInit)) {
                result = std::move(structInitilization.value());
            } else if (auto enumAccess = parseEnumAccess()) {
                result = std::move(enumAccess.value());
            } else if (auto referenceAccess = parseReferenceAccess()) {
                result = std::move(referenceAccess.value());
            } else if (auto varAccess = parseVariableAccess()) {
                result = std::move(varAccess.value());
            } else if (auto arrayInit = parseArrayInitializer(allowInit)) {
                result = std::move(arrayInit.value());
            } else if (auto matchExpression = parseMatchExpression()) {
                return std::move(matchExpression.value());
            } else if (auto lambdaExpression = parseLambdaExpression()) {
                result = std::move(lambdaExpression.value());
            }

            if (result) {
                assert(result.has_value() && result.value() != nullptr && "Parsed expression is null");
                if (canParseMemberAccess()) {
                    result = std::move(parseMemberAccess(result).value());
                }
                if (canParseTypeCast()) {
                    result = std::move(tryParseTypeCast(result).value());
                }

                if (canParseArrayAccess()) {
                    result = std::move(parseArrayAccess(result).value());
                }
                if (canParseRange()) {
                    result = std::move(parseRange(result).value());
                }
            }
            return result;
        }


        std::optional<std::shared_ptr<ast::ASTNode> > parseArrayAccess(
            std::optional<std::shared_ptr<ast::ASTNode> > value) {
            if (!canConsume(Token::LEFT_SQUAR)) {
                return std::nullopt;
            }

            consume(Token::LEFT_SQUAR);
            auto indexExpr = parseExpression(false);
            if (!indexExpr || !indexExpr.value()) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected expression inside array access '[]'",
                });
                return std::nullopt;
            }
            if (!canConsume(Token::RIGHT_SQUAR)) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected ']' at the end of array access",
                });
                return std::nullopt;
            }
            consume(Token::RIGHT_SQUAR);
            return parseExpression(false, std::make_shared<ast::ArrayAccess>(
                                       value.value()->expressionToken(), std::move(value.value()),
                                       std::move(indexExpr.value())));
        }

        [[nodiscard]] bool canParseMemberAccess() const {
            return canConsume(Token::DOT) && canConsume(Token::IDENTIFIER, 1);
        }

        [[nodiscard]] bool canParseArrayAccess() const {
            return canConsume(Token::LEFT_SQUAR);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseMemberAccess(
            std::optional<std::shared_ptr<ast::ASTNode> > origLhs) {
            if (!canParseMemberAccess()) {
                return origLhs;
            }

            consume(Token::DOT);
            Token funcNameToken = current();
            consume(Token::IDENTIFIER);
            if (!canConsume(Token::LEFT_CURLY)) {
                auto result = std::make_shared<ast::FieldAccess>(funcNameToken, std::move(origLhs.value()));
                if (canConsume(Token::DOT))
                    return parseMemberAccess(result);
                return result;
            }
            consume(Token::LEFT_CURLY);
            std::vector<std::shared_ptr<ast::ASTNode> > args;
            auto instanceNode = std::make_shared<ast::ReferenceAccess>(origLhs.value()->expressionToken(),
                                                                       std::move(origLhs.value()));
            while (!canConsume(Token::RIGHT_CURLY) && !canConsume(Token::END_OF_FILE)) {
                if (auto arg = parseExpression(true)) {
                    args.push_back(std::move(arg.value()));
                }
                if (canConsume(Token::COMMA)) {
                    consume(Token::COMMA);
                } else {
                    break;
                }
            }
            if (!canConsume(Token::RIGHT_CURLY)) {
                m_messages.push_back(ParserMessasge{
                    .outputType = OutputType::ERROR,
                    .token = current(),
                    .message = "expected ')' at the end of a method call",
                });
                return std::nullopt;
            }
            consume(Token::RIGHT_CURLY);
            std::vector<Token> namespacePrefix;

            return std::make_shared<ast::MethodCallNode>(funcNameToken, instanceNode, args);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseVariableAccess() {
            if (!canConsume(Token::IDENTIFIER)) {
                return std::nullopt;
            }
            auto nameToken = current();
            consume(Token::IDENTIFIER);

            return std::make_shared<ast::VariableAccess>(nameToken);
        }


        std::optional<std::shared_ptr<ast::ASTNode> > parseBaseExpression(bool allowInit,
                                                                          std::optional<std::shared_ptr<ast::ASTNode> >
                                                                          origLhs = std::nullopt,
                                                                          bool includeCompare = true) {
            auto lhs = (origLhs.has_value()) ? origLhs : tryParseToken(allowInit);


            if (lhs) {
                auto operatorToken = current();

                if (tryConsume(Token::PLUS)) {
                    auto rhs = tryParseToken(allowInit);

                    if (canConsume(Token::MUL) or canConsume(Token::DIV) or canConsume(Token::LEFT_CURLY)) {
                        rhs = parseBaseExpression(allowInit, rhs, false);
                    }
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after '+' operator",
                        });
                        return lhs;
                    }

                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::ADD,
                                               std::move(lhs.value()),
                                               std::move(rhs.value())));
                }
                if (tryConsume(Token::MINUS)) {
                    auto rhs = tryParseToken(allowInit);
                    if (canConsume(Token::MUL) or canConsume(Token::DIV) or canConsume(Token::LEFT_CURLY)) {
                        rhs = parseBaseExpression(allowInit, rhs, false);
                    }
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after '-' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::SUB,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }
                if (tryConsume(Token::MUL)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after '*' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::MUL,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }
                if (tryConsume(Token::DIV)) {
                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after '/' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::DIV,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }
                if (tryConsume(Token::PERCENT)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after '%' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::MOD,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (tryConsume(Token::AND)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after 'and' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::AND,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (tryConsume(Token::PIPE)) {
                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after 'or' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::OR,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }
                if (tryConsume(Token::LEFT_SHIFT)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after 'left shift' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::LEFT_SHIFT,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (tryConsume(Token::RIGHT_SHIFT)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after 'right shift' operator",
                        });
                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::RIGHT_SHIFT,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (tryConsume(Token::CARET)) {
                    auto rhs = tryParseToken(allowInit);
                    if (!rhs || !rhs.value()) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "missing right hand side expression after 'xor' operator",
                        });

                        return lhs;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::XOR,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (tryConsume(Token::INCREMENT)) {
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::INC,
                                               std::move(lhs.value())));
                }
                if (tryConsume(Token::DECREMENT)) {
                    return parseExpression(false,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::DEC,
                                               std::move(lhs.value())));
                }
            } else {
                auto operatorToken = current();
                if (canConsume(Token::MINUS)) {
                    consume(Token::MINUS);

                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected a right hand side after a '-'!"
                        });
                        return std::nullopt;
                    }
                    return parseExpression(allowInit,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::UNARY_MINUS,
                                               std::move(rhs.value())));
                }


                if (canConsume(Token::BITNOT)) {
                    consume(Token::BITNOT);
                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected a right hand side after a '~'!"
                        });
                        return std::nullopt;
                    }
                    return parseExpression(allowInit,
                                           std::make_shared<ast::BinaryExpression>(
                                               operatorToken, ast::BinaryOperator::NOT,
                                               std::move(rhs.value())));
                }
            }

            if (canConsume(Token::LEFT_CURLY)) {
                consume(Token::LEFT_CURLY);
                auto result = parseExpression(allowInit, std::nullopt);
                consume(Token::RIGHT_CURLY);
                if (lhs.has_value())
                    if (auto binOp = dynamic_cast<ast::BinaryExpression *>(lhs.value().get())) {
                        result = std::make_shared<ast::BinaryExpression>(
                            binOp->expressionToken(), binOp->binoperator(),
                            binOp->movelhs(),
                            std::move(result.value()));
                    }
                return parseExpression(allowInit, result);
            }

            if (includeCompare && lhs) {
                if (canConsume(Token::GREATER)) {
                    auto operatorToken = current();
                    consume(Token::GREATER);
                    if (canConsume(Token::EQUAL)) {
                        consume(Token::EQUAL);
                        auto rhs = parseBaseExpression(allowInit);
                        return std::make_shared<ast::Comparison>(operatorToken, ast::CMPOperator::GREATER_EQUAL,
                                                                 std::move(lhs.value()), std::move(rhs.value()));
                    }
                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected a right hand side after an '>'!"
                        });
                        return std::nullopt;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::Comparison>(
                                               operatorToken, ast::CMPOperator::GREATER, std::move(lhs.value()),
                                               std::move(rhs.value())));
                }
                if (canConsume(Token::LESS)) {
                    auto operatorToken = current();
                    consume(Token::LESS);
                    if (canConsume(Token::EQUAL)) {
                        consume(Token::EQUAL);
                        auto rhs = parseBaseExpression(allowInit);
                        return std::make_shared<ast::Comparison>(operatorToken, ast::CMPOperator::LESS_EQUAL,
                                                                 std::move(lhs.value()), std::move(rhs.value()));
                    } else if (canConsume(Token::GREATER)) {
                        consume(Token::GREATER);
                        auto rhs = parseBaseExpression(allowInit);
                        return parseExpression(false,
                                               std::make_shared<ast::Comparison>(
                                                   operatorToken, ast::CMPOperator::NOT_EQUALS,
                                                   std::move(lhs.value()), std::move(rhs.value())));
                    }
                    auto rhs = parseBaseExpression(allowInit);
                    if (!rhs) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected a right hand side after an '<'!"
                        });
                        return std::nullopt;
                    }
                    return parseExpression(false,
                                           std::make_shared<ast::Comparison>(
                                               operatorToken, ast::CMPOperator::LESS, std::move(lhs.value()),
                                               std::move(rhs.value())));
                }

                if (canConsume(Token::BANG) && canConsume(Token::EQUAL, 1)) {
                    consume(Token::BANG);
                    consume(Token::EQUAL);
                    auto operatorToken = current();
                    auto rhs = parseBaseExpression(allowInit);
                    return parseExpression(false,
                                           std::make_shared<ast::Comparison>(
                                               operatorToken, ast::CMPOperator::NOT_EQUALS,
                                               std::move(lhs.value()), std::move(rhs.value())));
                }

                if (canConsume(Token::EQUAL) && canConsume(Token::EQUAL, 1)) {
                    consume(Token::EQUAL);
                    consume(Token::EQUAL);
                    auto operatorToken = current();
                    auto rhs = parseBaseExpression(allowInit);
                    return parseExpression(false,
                                           std::make_shared<ast::Comparison>(
                                               operatorToken, ast::CMPOperator::EQUALS, std::move(lhs.value()),
                                               std::move(rhs.value())));
                }
            }

            return lhs;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseLogicalExpression(
            std::optional<std::shared_ptr<ast::ASTNode> > lhs) {
            if (canConsumeKeyWord("not")) {
                consumeKeyWord("not");
                auto token = current();
                auto rhs = parseExpression(false);
                return parseExpression(false,
                                       std::make_shared<ast::LogicalExpression>(token, ast::LogicalOperator::NOT,
                                           std::move(rhs.value())));
            } else if (canConsume(Token::BANG) && !canConsume(Token::EQUAL, 1)) {
                consume(Token::BANG);
                auto token = current();
                auto rhs = parseExpression(false);
                if (!rhs) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected a right hand side after an '!'!"
                    });
                    return std::nullopt;
                }
                return parseExpression(false,
                                       std::make_shared<ast::LogicalExpression>(token, ast::LogicalOperator::NOT,
                                           std::move(rhs.value())));
            }

            if (canConsume(Token::MUL) && !lhs) {
                auto operatorToken = current();
                consume(Token::MUL);
                auto rhs = parseExpression(false);
                return parseExpression(false,
                                       std::make_shared<ast::DerefNode>(
                                           operatorToken,
                                           std::move(rhs.value())));
            }

            if (!lhs)
                return std::nullopt;

            if (canConsumeKeyWord("or")) {
                consumeKeyWord("or");
                auto token = current();
                auto rhs = parseExpression(false);
                return parseExpression(false,
                                       std::make_shared<ast::LogicalExpression>(token, ast::LogicalOperator::OR,
                                           std::move(lhs.value()),
                                           std::move(rhs.value())));
            }
            if (canConsumeKeyWord("and")) {
                consumeKeyWord("and");
                auto token = current();
                auto rhs = parseExpression(false);
                return parseExpression(false,
                                       std::make_shared<
                                           ast::LogicalExpression>(token, ast::LogicalOperator::AND,
                                                                   std::move(lhs.value()),
                                                                   std::move(rhs.value())));
            }

            return lhs;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseExpression(const bool allowInit,
                                                                      std::optional<std::shared_ptr<ast::ASTNode> >
                                                                      origLhs = std::nullopt) {
            auto lhs = parseLogicalExpression(origLhs);
            if (!lhs)
                lhs = origLhs;

            if (!lhs)
                lhs = parseBaseExpression(allowInit);
            if (!lhs)
                return std::nullopt;

            std::optional<std::shared_ptr<ast::ASTNode> > result = std::nullopt;
            if (const auto rhs = parseLogicalExpression(parseBaseExpression(allowInit, lhs)))
                result = rhs;
            else
                result = lhs;

            if (result) {
                if (canParseMemberAccess()) {
                    result = std::move(parseMemberAccess(std::move(result)).value());
                }
                if (canParseTypeCast()) {
                    result = std::move(tryParseTypeCast(std::move(result)).value());
                }

                if (canParseArrayAccess()) {
                    result = std::move(parseArrayAccess(std::move(result)).value());
                }
                if (canParseRange()) {
                    result = std::move(parseRange(std::move(result)).value());
                }
            }
            return result;
        }

        [[nodiscard]] bool isAssignment() const {
            size_t offset = m_current + 1;
            while (offset < m_tokens.size()) {
                if (m_tokens[offset].type == Token::EQUAL) {
                    return true;
                }
                if (m_tokens[offset].type == Token::SEMICOLON) {
                    return false;
                }
                offset++;
            }
            return false;
        }

        [[nodiscard]] bool isBinaryAssignment() const {
            size_t offset = m_current + 1;
            while (offset < m_tokens.size()) {
                if (m_tokens[offset].type == Token::PLUS_EQUAL || m_tokens[offset].type == Token::MINUS_EQUAL ||
                    m_tokens[offset].type == Token::MULTIPLY_EQUAL || m_tokens[offset].type == Token::DIV_EQUAL) {
                    return true;
                }
                if (m_tokens[offset].type == Token::SEMICOLON) {
                    return false;
                }
                offset++;
            }
            return false;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseVariableAssignment() {
            if (!canConsume(Token::IDENTIFIER) || !isAssignment()) {
                return std::nullopt;
            }
            Token nameToken = current();
            auto varAccess = parseMemberAccess(std::move(parseVariableAccess()));
            if (!varAccess) {
                return std::nullopt;
            }
            bool isArrayAccess = false;
            std::optional<std::shared_ptr<ast::ASTNode> > indexNode = std::nullopt;
            if (tryConsume(Token::LEFT_SQUAR)) {
                isArrayAccess = true;
                if (!canConsume(Token::NUMBER) && !canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected number or identifier inside array access '[]' in variable assignment!"
                    });
                    return std::nullopt;
                }
                indexNode = parseExpression(false);
                if (!tryConsume(Token::RIGHT_SQUAR)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected ']' at the end of array access in variable assignment!"
                    });
                    return std::nullopt;
                }
            }
            if (!tryConsume(Token::EQUAL)) {
                m_messages.push_back(ParserMessasge{
                    .token = nameToken,
                    .message = "expected '=' after variable name in assignment!"
                });
                return varAccess;
            }
            auto value = parseExpression(true);
            if (!value) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected expression after '=' in variable assignment!"
                });
                return std::nullopt;
            }
            consume(Token::SEMICOLON);
            if (isArrayAccess) {
                return std::make_shared<ast::ArrayAssignment>(nameToken, std::move(varAccess.value()),
                                                              std::move(value.value()),
                                                              std::move(indexNode.value()));
            }
            if (auto fieldAccess = std::dynamic_pointer_cast<ast::FieldAccess>(varAccess.value())) {
                return std::make_shared<ast::FieldAssignment>(fieldAccess->expressionToken(),
                                                              std::move(fieldAccess),
                                                              std::move(value.value()));
            }
            return std::make_shared<ast::VariableAssignment>(varAccess.value()->expressionToken(),
                                                             std::move(value.value()));
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseBinaryAssignment() {
            if (!canConsume(Token::IDENTIFIER) || !isBinaryAssignment()) {
                return std::nullopt;
            }
            Token nameToken = current();
            auto varAccess = parseMemberAccess(std::move(parseVariableAccess()));
            if (!varAccess) {
                return std::nullopt;
            }
            std::optional<std::shared_ptr<ast::ASTNode> > indexNode = std::nullopt;
            if (tryConsume(Token::LEFT_SQUAR)) {
                if (!canConsume(Token::NUMBER) && !canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected number or identifier inside array access '[]' in variable assignment!"
                    });
                    return std::nullopt;
                }
                indexNode = parseExpression(false);
                if (!tryConsume(Token::RIGHT_SQUAR)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected ']' at the end of array access in variable assignment!"
                    });
                    return std::nullopt;
                }
            }
            ast::BinaryAssignmentOperator binAssignOp;
            if (tryConsume(Token::PLUS_EQUAL)) {
                binAssignOp = ast::BinaryAssignmentOperator::ADD;
            } else if (tryConsume(Token::MINUS_EQUAL)) {
                binAssignOp = ast::BinaryAssignmentOperator::SUB;
            } else if (tryConsume(Token::MULTIPLY_EQUAL)) {
                binAssignOp = ast::BinaryAssignmentOperator::MUL;
            } else if (tryConsume(Token::DIV_EQUAL)) {
                binAssignOp = ast::BinaryAssignmentOperator::DIV;
            } else {
                m_messages.push_back(ParserMessasge{
                    .token = nameToken,
                    .message = "expected binary assignment operator after variable name in assignment!"
                });
                return varAccess;
            }
            auto value = parseExpression(false);
            if (!value) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected expression after '=' in variable assignment!"
                });
                return std::nullopt;
            }
            consume(Token::SEMICOLON);
            return std::make_shared<ast::BinaryAssignmentExpression>(varAccess.value()->expressionToken(),
                                                                     binAssignOp,
                                                                     std::move(varAccess.value()),
                                                                     std::move(value.value()));
        }


        std::optional<std::shared_ptr<ast::ASTNode> > parseFieldAssignment() {
            if (!canConsume(Token::IDENTIFIER) || !canConsume(Token::DOT, 1) || !canConsume(Token::IDENTIFIER, 2) || !
                isAssignment()) {
                return std::nullopt;
            }

            auto varAccess = parseMemberAccess(parseVariableAccess());
            if (!varAccess) {
                return std::nullopt;
            }

            std::optional<std::shared_ptr<ast::ASTNode> > accessNode = std::nullopt;


            if (!tryConsume(Token::EQUAL)) {
                m_messages.push_back(ParserMessasge{
                    .token = varAccess.value()->expressionToken(),
                    .message = "expected '=' after variable name in field assignment!"
                });
                return std::nullopt;
            }
            auto value = parseExpression(false);
            if (!value) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected expression after '=' in variable assignment!"
                });
                return std::nullopt;
            }
            consume(Token::SEMICOLON);


            return std::make_shared<ast::FieldAssignment>(varAccess.value()->expressionToken(),
                                                          std::move(varAccess.value()),
                                                          std::move(value.value()));
        }

        std::optional<std::shared_ptr<ast::RawType> > parseRawType(
            const std::optional<Token> &expectedName = std::nullopt) {
            const Token nameToken = expectedName.value_or(current());

            if (tryConsumeKeyWord("fn")) {
                consume(Token::LEFT_CURLY);
                std::vector<std::shared_ptr<ast::RawType> > functionArgs;
                while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                    if (auto arg = parseRawType()) {
                        functionArgs.push_back(std::move(arg.value()));
                        tryConsume(Token::COMMA);
                    } else {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "a function argument but found '" + current().lexical() + "'"
                        });
                        break;
                    }
                }
                consume(Token::RIGHT_CURLY);
                consume(Token::COLON);
                auto returnType = parseRawType();
                if (!returnType) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected return type after ':' in function argument!"
                    });
                    return std::nullopt;
                }
                return std::make_shared<ast::FunctionRawType>(
                    nameToken, functionArgs, std::move(returnType.value()));
            }


            auto typeModifier = ast::TypeModifier::NONE;
            if (tryConsume(Token::MUL)) {
                typeModifier = ast::TypeModifier::POINTER;
            } else if (tryConsume(Token::AND)) {
                typeModifier = ast::TypeModifier::REFERENCE;
            }
            auto secondModifier = ast::TypeModifier::NONE;
            if (tryConsume(Token::MUL)) {
                secondModifier = ast::TypeModifier::POINTER;
            }

            std::vector<Token> namespaceElements;
            while (canConsume(Token::IDENTIFIER) && canConsume(Token::NS_SEPARATOR, 1)) {
                namespaceElements.push_back(current());
                consume(Token::IDENTIFIER);
                consume(Token::NS_SEPARATOR);
            }
            auto &typeToken = current();

            if (tryConsume(Token::IDENTIFIER)) {
                std::vector<std::shared_ptr<ast::RawType> > genericParams;
                if (tryConsume(Token::LESS)) {
                    while (auto subType = parseRawType()) {
                        genericParams.push_back(subType.value());

                        if (!tryConsume(Token::COMMA)) {
                            if (!canConsume(Token::GREATER)) {
                                m_messages.push_back(ParserMessasge{
                                    .token = current(),
                                    .message = "expected '>' to close generic struct declaration!"
                                });
                                return std::nullopt;
                            }
                        }
                    }
                    consume(Token::GREATER);
                }
                if (secondModifier != ast::TypeModifier::NONE) {
                    return std::make_shared<ast::PointerRawType>(typeToken, namespaceElements, typeModifier,
                                                                 std::make_shared<ast::RawType>(
                                                                     typeToken, namespaceElements, secondModifier,
                                                                     genericParams));
                }

                return std::make_shared<ast::RawType>(typeToken, namespaceElements, typeModifier, genericParams);
            }


            if (tryConsume(Token::LEFT_SQUAR)) {
                typeToken = current();
                auto rawType = parseRawType();
                if (!rawType) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected type after '[' in array type declaration!"
                    });
                }
                if (tryConsume(Token::SEMICOLON)) {
                    if (!canConsume(Token::NUMBER)) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected number after ';' in array type declaration!"
                        });
                        return std::nullopt;
                    }
                    const auto &sizeToken = current();
                    consume(Token::NUMBER);
                    consume(Token::RIGHT_SQUAR);
                    size_t size;
                    try {
                        size = std::stoul(sizeToken.lexical());
                    } catch (const std::exception &e) {
                        m_messages.push_back(ParserMessasge{
                            .token = sizeToken,
                            .message = "invalid array size '" + sizeToken.lexical() + "'!"
                        });
                        return std::nullopt;
                    }

                    return std::make_shared<ast::ArrayRawType>(typeToken, namespaceElements, typeModifier,
                                                               std::move(rawType.value()),
                                                               size);
                }
                consume(Token::RIGHT_SQUAR);
                return std::make_shared<ast::SliceRawType>(typeToken, namespaceElements, typeModifier,
                                                           std::move(rawType.value()));
            }
            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseVariableDeclaration() {
            if (!canConsumeKeyWord("let")) {
                return std::nullopt;
            }
            consumeKeyWord("let");
            bool constant = true;
            if (tryConsumeKeyWord("mut")) {
                constant = false;
            }
            Token &nameToken = current();
            if (!consume(Token::IDENTIFIER))
                next(); // we go further even with an error
            std::optional<std::shared_ptr<ast::RawType> > type = std::nullopt;
            if (tryConsume(Token::COLON)) {
                type = parseRawType();
                if (!type) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected type after ':' in variable declaration!"
                    });
                    return std::nullopt;
                }
            }


            std::optional<std::shared_ptr<ast::ASTNode> > value = std::nullopt;
            if (tryConsume(Token::EQUAL)) {
                value = parseExpression(true);
                consume(Token::SEMICOLON);
            } else {
                consume(Token::SEMICOLON);
            }

            return std::make_shared<ast::VariableDeclaration>(nameToken, type,
                                                              constant,
                                                              value);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseIfMacro(bool topLevel = false) {
            if (!canConsumeMacro("#if")) {
                return std::nullopt;
            }
            auto token = current();
            consumeMacro("#if");
            auto condition = parseExpression(false);
            if (!condition) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected condition expression after '#if'!"
                });
                return std::nullopt;
            }
            auto ifStatements = std::vector<std::shared_ptr<ast::ASTNode> >{};
            auto elseStatements = std::vector<std::shared_ptr<ast::ASTNode> >{};
            while (!canConsumeMacro("#endif") && !canConsumeMacro("#else") && !canConsumeMacro("#elif") && !canConsume(
                       Token::END_OF_FILE)) {
                // skip tokens until #endif
                auto stmt = parseStatement(topLevel);
                if (!stmt) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected statement after 'if'!"
                    });
                    return std::nullopt;
                } else {
                    ifStatements.push_back(std::move(stmt.value()));
                }
            }
            if (tryConsumeMacro("#else")) {
                while (!canConsumeMacro("#endif") && !canConsumeMacro("#else") && !canConsumeMacro("#elif") && !
                       canConsume(Token::END_OF_FILE)) {
                    // skip tokens until #endif
                    auto stmt = parseStatement(topLevel);
                    if (!stmt) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected statement after 'if'!"
                        });
                        return std::nullopt;
                    } else {
                        elseStatements.push_back(std::move(stmt.value()));
                    }
                }
            }
            consumeMacro("#endif");
            return std::make_shared<ast::IfMacro>(token, std::move(condition.value()), ifStatements,
                                                  elseStatements);
        }


        std::optional<std::shared_ptr<ast::ASTNode> > parseIfCondition() {
            if (!canConsumeKeyWord("if")) {
                return std::nullopt;
            }
            Token ifToken = current();
            consumeKeyWord("if");

            auto condition = parseExpression(false);
            if (!condition) {
                m_messages.push_back(ParserMessasge{
                    .token = ifToken,
                    .message = "expected condition expression after 'if'!"
                });
                return std::nullopt;
            }
            auto ifBlock = parseBlock();
            std::ignore = tryParseComment();
            std::optional<std::shared_ptr<ast::BlockNode> > elseBlock = std::nullopt;
            if (tryConsumeKeyWord("else")) {
                if (auto elseIf = parseIfCondition()) {
                    auto statements = std::vector<std::shared_ptr<ast::ASTNode> >{};
                    auto token = elseIf.value()->expressionToken();
                    statements.push_back(std::move(elseIf.value()));
                    elseBlock = std::make_shared<ast::BlockNode>(token, statements);
                } else {
                    elseBlock = parseBlock();
                }
            }
            return std::make_shared<ast::IfCondition>(ifToken, std::move(condition.value()), ifBlock,
                                                      elseBlock);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseBreak() {
            if (!canConsumeKeyWord("break")) {
                return std::nullopt;
            }
            Token breakToken = current();
            consumeKeyWord("break");
            consume(Token::SEMICOLON);
            return std::make_shared<ast::BreakStatement>(breakToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseContinue() {
            if (!canConsumeKeyWord("continue")) {
                return std::nullopt;
            }
            Token continueToken = current();
            consumeKeyWord("continue");
            consume(Token::SEMICOLON);
            return std::make_shared<ast::ContinueStatement>(continueToken);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseForLoop() {
            if (!canConsumeKeyWord("for")) {
                return std::nullopt;
            }
            Token forToken = current();
            consumeKeyWord("for");
            auto isConstant = tryConsumeKeyWord("let");

            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected identifier after 'for'!"
                });
                return std::nullopt;
            }
            Token iteratorToken = current();
            consume(Token::IDENTIFIER);
            if (!canConsumeKeyWord("in")) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected 'in' after iterator in 'for' loop!"
                });
                return std::nullopt;
            }
            consumeKeyWord("in");
            auto range = parseExpression(false);
            if (!range) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected start expression after 'in' in 'for' loop!"
                });
                return std::nullopt;
            }

            auto block = parseBlock();
            return std::make_shared<ast::ForLoop>(forToken, iteratorToken, std::move(range.value()),
                                                  isConstant, block);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseWhileLoop() {
            if (!canConsumeKeyWord("while")) {
                return std::nullopt;
            }
            Token whileToken = current();
            consumeKeyWord("while");
            auto condition = parseExpression(false);
            if (!condition) {
                m_messages.push_back(ParserMessasge{
                    .token = whileToken,
                    .message = "expected condition expression after 'while'!"
                });
                return std::nullopt;
            }
            auto block = parseBlock();
            return std::make_shared<ast::WhileLoop>(whileToken, std::move(condition.value()), block);
        }


        [[nodiscard]] bool canParseDestructureTuple() const {
            size_t current = m_current;
            if (current >= m_tokens.size()) {
                return false;
            }
            if (m_tokens[current].type != Token::IDENTIFIER) {
                return false;
            }
            current++;
            if (m_tokens[current].type != Token::NS_SEPARATOR) {
                return false;
            }
            current++;
            if (m_tokens[current].type != Token::IDENTIFIER) {
                return false;
            }
            current++;
            if (m_tokens[current].type == Token::LEFT_CURLY) {
                return true;
            }
            return false;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseDestructureTuple() {
            if (!canParseDestructureTuple()) {
                return std::nullopt;
            }
            auto unionName = current();
            consume(Token::IDENTIFIER);
            consume(Token::NS_SEPARATOR);
            auto unionVariant = current();
            consume(Token::IDENTIFIER);
            consume(Token::LEFT_CURLY);
            std::vector<Token> memberNames;
            while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                auto name = current();
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected identifier in destructure tuple!"
                    });
                    return std::nullopt;
                }
                consume(Token::IDENTIFIER);
                memberNames.push_back(name);
                tryConsume(Token::COMMA);
            }
            consume(Token::RIGHT_CURLY);
            return std::make_shared<ast::DestructureTuple>(unionVariant, unionName, memberNames);
        }

        [[nodiscard]] bool canParseDestructureStruct() const {
            size_t current = m_current;
            if (current >= m_tokens.size()) {
                return false;
            }
            if (m_tokens[current].type != Token::IDENTIFIER) {
                return false;
            }
            current++;
            if (m_tokens[current].type != Token::NS_SEPARATOR) {
                return false;
            }
            current++;
            if (m_tokens[current].type != Token::IDENTIFIER) {
                return false;
            }
            current++;
            if (m_tokens[current].type == Token::OPEN_BRACE) {
                return true;
            }
            return false;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseDestructureStruct() {
            if (!canParseDestructureStruct()) {
                return std::nullopt;
            }
            auto unionName = current();
            consume(Token::IDENTIFIER);
            consume(Token::NS_SEPARATOR);
            auto unionVariant = current();
            consume(Token::IDENTIFIER);
            consume(Token::OPEN_BRACE);
            std::vector<Token> memberNames;
            while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                auto name = current();
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected identifier in destructure tuple!"
                    });
                    return std::nullopt;
                }
                consume(Token::IDENTIFIER);
                memberNames.push_back(name);
                tryConsume(Token::COMMA);
            }
            consume(Token::CLOSE_BRACE);
            return std::make_shared<ast::DestructureStruct>(unionVariant, unionName, memberNames);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > tryParseMatchToken() {
            std::optional<std::shared_ptr<ast::ASTNode> > result = std::nullopt;
            if (auto number = parseNumber()) {
                result = std::move(number.value());
            } else if (auto typedNumber = parseTypedNumber()) {
                result = std::move(typedNumber.value());
            } else if (auto octNumber = parseOctNumber()) {
                result = std::move(octNumber.value());
            } else if (auto hexNumber = parseHexNumber()) {
                result = std::move(hexNumber.value());
            } else if (auto binNumber = parseBinNumber()) {
                result = std::move(binNumber.value());
            } else if (auto floatNumber = parseFloatNumber()) {
                result = std::move(floatNumber.value());
            } else if (auto string = parseString()) {
                result = std::move(string.value());
            } else if (auto interpolatedString = parseInterpolatedString()) {
                result = std::move(interpolatedString.value());
            } else if (auto rawString = parseRawString()) {
                result = std::move(rawString.value());
            } else if (auto character = parseChar()) {
                result = std::move(character.value());
            } else if (auto boolean = parseBoolean()) {
                result = std::move(boolean.value());
            } else if (auto nullPointer = parseNull()) {
                result = std::move(nullPointer.value());
            } else if (auto destructureStruct = parseDestructureStruct()) {
                result = std::move(destructureStruct.value());
            } else if (auto destructureTuple = parseDestructureTuple()) {
                result = std::move(destructureTuple.value());
            } else if (auto enumValue = parseEnumValue()) {
                result = std::move(enumValue.value());
            } else if (auto varAccess = parseVariableAccess()) {
                result = std::move(varAccess.value());
            }

            if (result) {
                assert(result.has_value() && result.value() != nullptr && "Parsed expression is null");

                if (canParseTypeCast()) {
                    result = std::move(tryParseTypeCast(result).value());
                }
                if (canParseRange()) {
                    result = std::move(parseRange(result).value());
                }
            }
            return result;
        }


        std::optional<ast::MatchCase> parseMatch() {
            auto token = tryParseMatchToken();
            if (!token) {
                return std::nullopt;
            }
            std::vector<std::shared_ptr<ast::ASTNode> > matchKeys;
            while (tryConsume(Token::PIPE)) {
                auto nextKey = tryParseMatchToken();
                if (!nextKey) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected match key after '|' in a match expression!"
                    });
                    return std::nullopt;
                }
                matchKeys.push_back(std::move(nextKey.value()));
            }
            auto implicitBlockStart = current();
            consume(Token::EQUAL);
            consume(Token::GREATER);
            auto expression = parseExpression(false);
            if (!expression) {
                expression = parseBlock();
            } else {
                auto statements = std::vector<std::shared_ptr<ast::ASTNode> >{std::move(expression.value())};
                expression = std::make_shared<ast::BlockNode>(implicitBlockStart, statements);
            }
            if (!expression) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "Missing expression after '=>' in a match expression!"
                });
                return std::nullopt;
            }
            consume(Token::COMMA);
            matchKeys.push_back(std::move(token.value()));
            return ast::MatchCase{
                .matchKeys = matchKeys,
                .expression = std::move(expression.value())
            };
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseMatchExpression() {
            Token name = current();
            if (!canConsumeKeyWord("match")) {
                return std::nullopt;
            }
            consumeKeyWord("match");
            auto identifier = parseExpression(false);
            if (!identifier) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "Missing identifier in match expression!"
                });
            }
            consume(Token::OPEN_BRACE);
            std::vector<ast::MatchCase> matchCases;
            while (true) {
                std::ignore = tryParseComment();
                auto parsedMatch = parseMatch();
                if (!parsedMatch) {
                    break;
                }
                matchCases.emplace_back(std::move(parsedMatch.value()));
            }
            consume(Token::CLOSE_BRACE);
            if (!identifier)
                return std::nullopt;
            return std::make_shared<ast::MatchExpression>(name, std::move(identifier.value()), matchCases);
        }

        std::optional<std::shared_ptr<ast::BlockNode> > tryParseBlock() {
            if (!canConsume(Token::OPEN_BRACE)) {
                return std::nullopt;
            }
            return parseBlock();
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseDefer() {
            if (!canConsumeKeyWord("defer")) {
                return std::nullopt;
            }
            Token deferToken = current();
            consumeKeyWord("defer");
            std::shared_ptr<ast::ASTNode> statement = nullptr;
            if (auto deferedStatement = tryParseDeferableStatement()) {
                statement = std::move(deferedStatement.value());
            } else {
                if (auto block = tryParseBlock()) {
                    statement = std::move(block.value());
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = deferToken,
                        .message = "expected block after 'defer' statement!"
                    });
                    tryConsume(Token::SEMICOLON);
                    return std::nullopt;
                }
            }
            return std::make_shared<ast::DeferStatement>(deferToken, statement);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > tryParseDeferableStatement() {
            if (auto functionCall = parseFunctionCall()) {
                return std::move(functionCall.value());
            } else if (auto returnStatement = parseReturnStatement()) {
                return std::move(returnStatement.value());
            } else if (auto varDecl = parseVariableDeclaration()) {
                return std::move(varDecl.value());
            } else if (auto methodCall = parseMethodCall()) {
                return std::move(methodCall.value());
            } else if (auto varAssign = parseVariableAssignment()) {
                return std::move(varAssign.value());
            } else if (auto fieldAssign = parseFieldAssignment()) {
                return std::move(fieldAssign.value());
            } else if (auto ifCondition = parseIfCondition()) {
                return std::move(ifCondition.value());
            } else if (auto whileLoop = parseWhileLoop()) {
                return std::move(whileLoop.value());
            } else if (auto forLoop = parseForLoop()) {
                return std::move(forLoop.value());
            } else if (auto matchStatement = parseMatchExpression()) {
                return std::move(matchStatement.value());
            } else {
                return std::nullopt;
            }
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseStatement(bool allowTopLevel = false,
                                                                     bool consumeSemicolon = true) {
            std::optional<std::shared_ptr<ast::ASTNode> > result = std::nullopt;
            if (auto functionCall = parseFunctionCall()) {
                result = std::move(functionCall.value());
            } else if (auto deferStatement = parseDefer()) {
                result = std::move(deferStatement.value());
            } else if (auto returnStatement = parseReturnStatement()) {
                result = std::move(returnStatement.value());
            } else if (auto varDecl = parseVariableDeclaration()) {
                result = std::move(varDecl.value());
            } else if (auto methodCall = parseMethodCall()) {
                result = std::move(methodCall.value());
            } else if (auto varAssign = parseVariableAssignment()) {
                result = std::move(varAssign.value());
            } else if (auto fieldAssign = parseFieldAssignment()) {
                result = std::move(fieldAssign.value());
            } else if (auto binaryAssign = parseBinaryAssignment()) {
                result = std::move(binaryAssign.value());
            } else if (auto ifCondition = parseIfCondition()) {
                result = std::move(ifCondition.value());
            } else if (auto whileLoop = parseWhileLoop()) {
                result = std::move(whileLoop.value());
            } else if (auto forLoop = parseForLoop()) {
                result = std::move(forLoop.value());
            } else if (auto breakStmt = parseBreak()) {
                result = std::move(breakStmt.value());
            } else if (auto continueStmt = parseContinue()) {
                result = std::move(continueStmt.value());
            } else if (auto matchStatement = parseMatchExpression()) {
                result = std::move(matchStatement.value());
            } else if (auto expr = parseExpression(allowTopLevel)) {
                result = std::move(expr.value());
            }
            if (!result && allowTopLevel) {
                if (auto useModule = parseUseModule()) {
                    result = std::move(useModule.value());
                } else if (auto structDef = parseStructDeclaration()) {
                    result = std::move(structDef.value());
                } else if (auto interfaceDef = parseInterfaceDeclaration()) {
                    result = std::move(interfaceDef.value());
                } else if (auto enumDef = parseEnumDeclaration()) {
                    result = std::move(enumDef.value());
                } else if (auto taggedUnion = parseTaggedUnion()) {
                    result = std::move(taggedUnion.value());
                } else if (auto functionDef = parseFunctionDefinition()) {
                    result = std::move(functionDef.value());
                } else if (auto externFunctionDef = parseExternFunctionDefinition()) {
                    result = std::move(externFunctionDef.value());
                } else if (auto annotation = parseAnnotation()) {
                    result = std::move(annotation.value());
                } else if (auto typeDefinition = parseTypeDefinition()) {
                    result = std::move(typeDefinition.value());
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "unexpected token found while parsing statement" +
                                   std::string(magic_enum::enum_name(current().type)) + "!"
                    });
                    next();
                    if (current().type == Token::END_OF_FILE) {
                        return std::nullopt;
                    }
                }
            }

            if (result && consumeSemicolon) {
                tryConsume(Token::SEMICOLON);
            }
            return result;
        }

        std::shared_ptr<ast::BlockNode> parseBlock() {
            Token &token = current();
            consume(Token::OPEN_BRACE);
            std::vector<std::shared_ptr<ast::ASTNode> > nodes;

            while (!canConsume(Token::CLOSE_BRACE)) {
                bool parsedComment = tryParseComment2();
                if (auto stmt = parseStatement()) {
                    nodes.push_back(stmt.value());
                } else if (auto ifMacro = parseIfMacro()) {
                    nodes.push_back(ifMacro.value());
                } else if (!parsedComment) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "unexpected token found " +
                                   std::string(magic_enum::enum_name(current().type)) + "!"
                    });
                    next();
                    if (current().type == Token::END_OF_FILE) {
                        break;
                    }
                }
            }
            consume(Token::CLOSE_BRACE);

            return std::make_shared<ast::BlockNode>(token, nodes);
        }

        std::optional<ast::FunctionArgument> tryParseFunctionArgument() {
            if (!canConsume(Token::IDENTIFIER))
                return std::nullopt;
            const Token nameToken = current();
            consume(Token::IDENTIFIER);
            bool isConstant = true;
            std::optional<std::shared_ptr<ast::RawType> > type = std::nullopt;
            if (tryConsume(Token::COLON)) {
                isConstant = !tryConsumeKeyWord("mut");
                if (tryConsumeKeyWord("fn")) {
                    consume(Token::LEFT_CURLY);
                    std::vector<std::shared_ptr<ast::RawType> > functionArgs;
                    while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                        if (auto arg = parseRawType()) {
                            functionArgs.push_back(std::move(arg.value()));
                            tryConsume(Token::COMMA);
                        } else {
                            m_messages.push_back(ParserMessasge{
                                .token = current(),
                                .message = "a function argument but found '" + current().lexical() + "'"
                            });
                            break;
                        }
                    }
                    consume(Token::RIGHT_CURLY);
                    consume(Token::COLON);
                    auto returnType = parseRawType();
                    if (!returnType) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected return type after ':' in function argument!"
                        });
                        return std::nullopt;
                    }
                    return ast::FunctionArgument(nameToken,
                                                 std::make_shared<ast::FunctionRawType>(
                                                     nameToken, functionArgs, std::move(returnType.value())),
                                                 isConstant);
                }
                type = parseRawType();
                if (!type) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected type after ':' in function argument!"
                    });
                    return std::nullopt;
                }
            }
            return ast::FunctionArgument(nameToken, type, isConstant);
        }

        std::optional<std::shared_ptr<ast::RawType> > parseExternType() {
            if (canConsumeKeyWord("extern") && canConsumeKeyWord("type", 1)) {
                consumeKeyWord("extern");
                consumeKeyWord("type");

                auto type = parseRawType();
                consume(Token::SEMICOLON);
                return type;
            }
            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseTypeDefinition() {
            if (!canConsumeKeyWord("type")) {
                return std::nullopt;
            }
            Token nameToken = current();
            consumeKeyWord("type");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected type name after 'type' keyword!"
                });
                return std::nullopt;
            }
            Token name = current();
            consume(Token::IDENTIFIER);
            consume(Token::EQUAL);
            auto type = parseRawType(name);
            if (!type) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected type after 'type' keyword!"
                });
                return std::nullopt;
            }
            consume(Token::SEMICOLON);
            return std::make_shared<ast::TypeDefinition>(name, std::move(type.value()));
        }


        std::optional<std::shared_ptr<ast::RawAnnotation> > parseAnnotation() {
            if (!canConsume(Token::ANNOTATION)) {
                return std::nullopt;
            }
            Token annotationToken = current();
            consume(Token::ANNOTATION);
            std::string name = annotationToken.lexical().substr(1); // Remove '@' character
            std::vector<ast::AnnotationArgument> args;
            if (tryConsume(Token::LEFT_CURLY)) {
                while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                    auto argName = current();
                    consume(Token::IDENTIFIER);

                    consume(Token::EQUAL);

                    if (auto value = parseExpression(false)) {
                        args.push_back(ast::AnnotationArgument{
                            .name = argName.lexical(),
                            .value = std::move(value.value())
                        });
                        tryConsume(Token::COMMA);
                    } else {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected annotation argument but found '" + current().lexical() + "'"
                        });
                        break;
                    }
                }
                consume(Token::RIGHT_CURLY);
            }

            return std::make_shared<ast::RawAnnotation>(annotationToken, name, args);
        }

        std::optional<std::shared_ptr<ast::FunctionDefinitionBase> > parseExternFunctionDefinition() {
            if (canConsumeKeyWord("extern")) {
                consumeKeyWord("extern");
                auto visibility = tryConsumeKeyWord("pub")
                                      ? ast::VisibilityModifier::PUBLIC
                                      : ast::VisibilityModifier::PRIVATE;


                if (!canConsumeKeyWord("fn")) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected 'fn' after 'extern'!"
                    });
                    return std::nullopt;
                }
                consumeKeyWord("fn");
                Token nameToken = current();
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected a function name but found a '" + nameToken.lexical() + "'"
                    });
                    return std::nullopt;
                }
                consume(Token::IDENTIFIER);

                consume(Token::LEFT_CURLY);
                std::vector<ast::FunctionArgument> functionArgs;
                while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                    if (auto arg = tryParseFunctionArgument()) {
                        functionArgs.push_back(std::move(arg.value()));
                        tryConsume(Token::COMMA);
                    } else {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "a function argument but found '" + current().lexical() + "'"
                        });
                        break;
                    }
                    if (canConsume(Token::RIGHT_CURLY))
                        break;
                }

                consume(Token::RIGHT_CURLY);
                consume(Token::COLON);
                auto returnType = parseRawType();
                auto lastDeclarationToken = current();
                consume(Token::SEMICOLON);
                auto annotations = std::vector<std::shared_ptr<ast::RawAnnotation> >{};
                // Collect annotations
                for (auto &m_pendingAnnotation: m_pendingAnnotations) {
                    annotations.push_back(m_pendingAnnotation);
                }
                m_pendingAnnotations.clear();
                return std::make_shared<ast::ExternFunctionDefinition>(nameToken,
                                                                       lastDeclarationToken,
                                                                       functionArgs,
                                                                       returnType,
                                                                       annotations, visibility);
            }
            return std::nullopt;
        }

        std::optional<std::shared_ptr<ast::FunctionDefinitionBase> > parseLambdaExpression() {
            if (!canConsume(Token::PIPE)) {
                return std::nullopt;
            }
            Token lambdaToken = current();
            consume(Token::PIPE);
            std::vector<ast::FunctionArgument> functionArgs;
            while (!canConsume(Token::PIPE) && hasNext()) {
                if (auto arg = tryParseFunctionArgument()) {
                    functionArgs.push_back(std::move(arg.value()));
                    tryConsume(Token::COMMA);
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected a lambda argument but found '" + current().lexical() + "'"
                    });
                    break;
                }
            }
            consume(Token::PIPE);
            auto lastDeclarationToken = current();
            std::optional<std::shared_ptr<ast::RawType> > returnType = std::nullopt;
            if (tryConsume(Token::COLON)) {
                returnType = parseRawType();
                if (!returnType) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected return type after ':' in lambda expression!"
                    });
                    return std::nullopt;
                }
            }

            auto block = tryParseBlock();

            if (!block) {
                auto blockStmt = parseStatement(true, false);
                auto token = blockStmt.value()->expressionToken();
                auto stmts = std::vector<std::shared_ptr<ast::ASTNode> >{

                };
                stmts.push_back(std::move(blockStmt.value()));

                block = std::make_shared<ast::BlockNode>(token,
                                                         stmts);
            }

            auto annotations = std::vector<std::shared_ptr<ast::RawAnnotation> >{};
            // Collect annotations
            for (auto &m_pendingAnnotation: m_pendingAnnotations) {
                annotations.push_back(m_pendingAnnotation);
            }
            m_pendingAnnotations.clear();


            return std::make_shared<ast::LambdaExpression>(lambdaToken, lastDeclarationToken, functionArgs, returnType,
                                                           std::move(block.value()), annotations);
        }

        std::optional<std::shared_ptr<ast::FunctionDefinition> > parseFunctionDefinition(bool isMethod = false) {
            if (!canConsumeKeyWord("fn") && !(canConsumeKeyWord("pub") && canConsumeKeyWord("fn", 1))) {
                return std::nullopt;
            }
            auto visibility = tryConsumeKeyWord("pub")
                                  ? ast::VisibilityModifier::PUBLIC
                                  : ast::VisibilityModifier::PRIVATE;
            consumeKeyWord("fn");
            Token nameToken = current();
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected a function name but found a '" + nameToken.lexical() + "'"
                });
                return std::nullopt;
            }
            consume(Token::IDENTIFIER);

            std::optional<Token> genericParam = std::nullopt;
            if (tryConsume(Token::LESS)) {
                genericParam = current();
                consume(Token::IDENTIFIER);


                if (!canConsume(Token::GREATER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected '>' to close generic struct declaration!"
                    });
                    return std::nullopt;
                }
                consume(Token::GREATER);
            }

            consume(Token::LEFT_CURLY);
            std::vector<ast::FunctionArgument> functionArgs;
            while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                if (auto arg = tryParseFunctionArgument()) {
                    functionArgs.push_back(std::move(arg.value()));
                    tryConsume(Token::COMMA);
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "a function argument but found '" + current().lexical() + "'"
                    });
                    break;
                }
                if (canConsume(Token::RIGHT_CURLY))
                    break;
            }
            auto lastDeclarationToken = current();

            consume(Token::RIGHT_CURLY);
            std::optional<std::shared_ptr<ast::RawType> > returnType = std::nullopt;
            if (tryConsume(Token::COLON)) {
                returnType = parseRawType();
                if (!returnType) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "Return type for the function is missing after the ':'."
                    });
                }
            }


            auto block = parseBlock();
            auto annotations = std::vector<std::shared_ptr<ast::RawAnnotation> >{};
            // Collect annotations
            for (auto &m_pendingAnnotation: m_pendingAnnotations) {
                annotations.push_back(m_pendingAnnotation);
            }
            m_pendingAnnotations.clear();
            return std::make_shared<ast::FunctionDefinition>(nameToken,
                                                             lastDeclarationToken,
                                                             functionArgs,
                                                             returnType,
                                                             block,
                                                             genericParam,
                                                             annotations,
                                                             visibility);
        }

        [[nodiscard]] bool isFunctionCall() const {
            int lookaheadIndex = 0;
            if (!canConsume(Token::IDENTIFIER))
                return false;
            lookaheadIndex++;
            while (canConsume(Token::NS_SEPARATOR, lookaheadIndex)) {
                lookaheadIndex++;
                if (!canConsume(Token::IDENTIFIER, lookaheadIndex)) {
                    return false;
                }
                lookaheadIndex++;
            }
            if (canConsume(Token::LESS, lookaheadIndex)) {
                lookaheadIndex++;
                if (canConsume(Token::LEFT_SQUAR, lookaheadIndex)) {
                    lookaheadIndex++;
                }
                if (canConsume(Token::MUL, lookaheadIndex)) {
                    lookaheadIndex++;
                }
                if (!canConsume(Token::IDENTIFIER, lookaheadIndex)) {
                    return false;
                }
                lookaheadIndex++;
                if (canConsume(Token::RIGHT_SQUAR, lookaheadIndex)) {
                    lookaheadIndex++;
                }
                if (!canConsume(Token::GREATER, lookaheadIndex)) {
                    return false;
                }
                lookaheadIndex++;
            }

            if (!canConsume(Token::LEFT_CURLY, lookaheadIndex)) {
                return false;
            }
            return true;
        }

        [[nodiscard]] bool isMethodCall() const {
            int lookaheadIndex = 0;
            while (canConsume(Token::IDENTIFIER, lookaheadIndex)) {
                lookaheadIndex++;
                if (!canConsume(Token::DOT, lookaheadIndex)) {
                    break;
                }
                lookaheadIndex++;
            }
            if (!canConsume(Token::LEFT_CURLY, lookaheadIndex)) {
                return false;
            }
            return true;
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseMethodCall() {
            if (!isMethodCall()) {
                return std::nullopt;
            }
            return parseMemberAccess(parseVariableAccess());
        }

        std::optional<std::shared_ptr<ast::FunctionCallNode> > parseFunctionCall() {
            if (!isFunctionCall()) {
                return std::nullopt;
            }
            auto nameToken = current();
            std::vector<Token> namespacePrefix;
            consume(Token::IDENTIFIER);
            while (canConsume(Token::NS_SEPARATOR)) {
                namespacePrefix.push_back(nameToken);
                consume(Token::NS_SEPARATOR);
                nameToken = current();
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected identifier after '::' in function call!"
                    });
                    return std::nullopt;
                }
                consume(Token::IDENTIFIER);
            }

            std::optional<std::shared_ptr<ast::RawType> > genericParam = std::nullopt;
            if (tryConsume(Token::LESS)) {
                genericParam = parseRawType();


                if (!canConsume(Token::GREATER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected '>' to close generic struct declaration!"
                    });
                    return std::nullopt;
                }
                consume(Token::GREATER);
            }

            consume(Token::LEFT_CURLY);
            std::vector<std::shared_ptr<ast::ASTNode> > args;
            while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                if (auto arg = parseExpression(true)) {
                    args.push_back(std::move(arg.value()));
                    if (canConsume(Token::COMMA)) {
                        consume(Token::COMMA);
                    }
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "unexpected token found in function call arguments " +
                                   std::string(magic_enum::enum_name(current().type)) + "!"
                    });
                    next();
                }
            }
            consume(Token::RIGHT_CURLY);
            return std::make_shared<ast::FunctionCallNode>(nameToken, namespacePrefix, args, genericParam);
        }

        std::optional<std::shared_ptr<ast::UseModule> > parseUseModule() {
            if (!canConsumeKeyWord("use")) {
                return std::nullopt;
            }
            consumeKeyWord("use");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected module name after 'use'!"
                });
                return std::nullopt;
            }
            std::vector<Token> modulePath;
            while (canConsume(Token::IDENTIFIER)) {
                Token moduleName = current();
                consume(Token::IDENTIFIER);
                modulePath.push_back(moduleName);
                if (canConsume(Token::NS_SEPARATOR)) {
                    consume(Token::NS_SEPARATOR);
                } else {
                    break;
                }
            }
            std::optional<Token> aliasName = std::nullopt;
            if (tryConsumeKeyWord("as")) {
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected alias name after 'as' in use module statement!"
                    });
                    return std::nullopt;
                }
                aliasName = current();
                consume(Token::IDENTIFIER);
            }
            consume(Token::SEMICOLON);
            return std::make_shared<ast::UseModule>(modulePath, aliasName);
        }

        std::optional<std::shared_ptr<ast::FunctionSignature> > parseFunctionSignature() {
            if (!canConsumeKeyWord("fn")) {
                return std::nullopt;
            }
            consumeKeyWord("fn");
            Token nameToken = current();
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = nameToken,
                    .message = "expected a function name but found a '" + nameToken.lexical() + "'"
                });
                return std::nullopt;
            }
            consume(Token::IDENTIFIER);

            consume(Token::LEFT_CURLY);
            std::vector<ast::FunctionArgument> functionArgs;
            while (!canConsume(Token::RIGHT_CURLY) && hasNext()) {
                if (auto arg = tryParseFunctionArgument()) {
                    functionArgs.push_back(std::move(arg.value()));
                    tryConsume(Token::COMMA);
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "a function argument but found '" + current().lexical() + "'"
                    });
                    break;
                }
                if (canConsume(Token::RIGHT_CURLY))
                    break;
            }
            auto lastDeclarationToken = current();

            consume(Token::RIGHT_CURLY);
            consume(Token::COLON);
            auto returnType = parseRawType();
            consume(Token::SEMICOLON);
            auto annotations = std::vector<std::shared_ptr<ast::RawAnnotation> >{};
            // Collect annotations
            for (auto &m_pendingAnnotation: m_pendingAnnotations) {
                annotations.push_back(m_pendingAnnotation);
            }
            m_pendingAnnotations.clear();
            return std::make_shared<ast::FunctionSignature>(nameToken, lastDeclarationToken, functionArgs, returnType,
                                                            annotations);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseInterfaceDeclaration() {
            if (!canConsumeKeyWord("interface")) {
                return std::nullopt;
            }
            consumeKeyWord("interface");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected interface name after 'interface'!"
                });
                return std::nullopt;
            }
            Token interfaceName = current();
            consume(Token::IDENTIFIER);
            consume(Token::OPEN_BRACE);
            std::vector<std::shared_ptr<ast::FunctionSignature> > methodSignatures;

            while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                if (auto annotation = parseAnnotation()) {
                    m_pendingAnnotations.push_back(std::move(annotation.value()));
                    continue;
                }
                auto comment = tryParseComment();
                auto methodSignature = parseFunctionSignature();
                if (!methodSignature) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected method signature in interface declaration!"
                    });
                    break;
                }
                setBlockCommentToken(comment, methodSignature.value());
                methodSignatures.push_back(std::move(methodSignature.value()));
                tryConsume(Token::SEMICOLON);
            }

            consume(Token::CLOSE_BRACE);
            return std::make_shared<ast::InterfaceDeclaration>(interfaceName, methodSignatures);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseStructDeclaration() {
            if (!canConsumeKeyWord("struct")) {
                return std::nullopt;
            }
            consumeKeyWord("struct");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected struct name after 'struct'!"
                });
                return std::nullopt;
            }
            Token structName = current();
            consume(Token::IDENTIFIER);
            std::vector<Token> genericParams;
            if (tryConsume(Token::LESS)) {
                while (canConsume(Token::IDENTIFIER)) {
                    auto genericParam = current();
                    genericParams.emplace_back(genericParam);
                    consume(Token::IDENTIFIER);
                    if (!tryConsume(Token::COMMA)) {
                        break;
                    }
                }

                if (!canConsume(Token::GREATER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected '>' to close generic struct declaration!"
                    });
                    return std::nullopt;
                }
                consume(Token::GREATER);
            }
            std::vector<Token> interfaceNames;
            if (tryConsumeKeyWord("implements")) {
                while (canConsume(Token::IDENTIFIER)) {
                    // We currently do not store the implemented interfaces, but we can extend this later
                    interfaceNames.push_back(current());
                    consume(Token::IDENTIFIER);
                    tryConsume(Token::COMMA);
                }
            }

            consume(Token::OPEN_BRACE);
            std::vector<ast::StructField> fields;
            std::vector<std::shared_ptr<ast::FunctionDefinition> > methods;

            while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                if (auto annotation = parseAnnotation()) {
                    m_pendingAnnotations.push_back(std::move(annotation.value()));
                    continue;
                }
                auto comment = tryParseComment();
                if (auto method = parseFunctionDefinition(true)) {
                    setBlockCommentToken(comment, method);
                    methods.push_back(std::move(method.value()));
                    continue;
                }
                ast::VisibilityModifier visibilityModifier = ast::VisibilityModifier::PRIVATE;
                if (canConsumeKeyWord("pub") && canConsume(Token::IDENTIFIER, 1)) {
                    consumeKeyWord("pub");
                    visibilityModifier = ast::VisibilityModifier::PUBLIC;
                }
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected field name in struct declaration!"
                    });
                }
                auto fieldName = current();
                consume(Token::IDENTIFIER);
                consume(Token::COLON);
                auto type = parseRawType();
                if (!type) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected type after field name in struct declaration!"
                    });
                    return std::nullopt;
                }

                fields.push_back(ast::StructField{
                    .visibilityModifier = visibilityModifier, .name = fieldName, .type = std::move(type.value())
                });
                tryConsume(Token::COMMA);
            }


            consume(Token::CLOSE_BRACE);
            return std::make_shared<ast::StructDeclaration>(structName, fields,
                                                            methods, interfaceNames, genericParams);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseTaggedUnion() {
            if (!canConsumeKeyWord("union")) {
                return std::nullopt;
            }
            consumeKeyWord("union");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected union name after 'union'!"
                });
                return std::nullopt;
            }
            Token unionName = current();
            consume(Token::IDENTIFIER);

            std::vector<Token> genericParams;
            std::vector<ast::UnionVariant> variants;
            if (tryConsume(Token::LESS)) {
                while (canConsume(Token::IDENTIFIER)) {
                    auto genericParamToken = current();
                    consume(Token::IDENTIFIER);
                    genericParams.push_back(genericParamToken);
                    if (!tryConsume(Token::COMMA)) {
                        if (!canConsume(Token::GREATER)) {
                            m_messages.push_back(ParserMessasge{
                                .token = current(),
                                .message = "expected '>' to close generic tagged union!"
                            });
                            return std::nullopt;
                        }
                        consume(Token::GREATER);
                    }
                }
            }

            consume(Token::OPEN_BRACE);
            std::vector<std::shared_ptr<ast::FunctionDefinition> > methods;
            while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                auto comment = tryParseComment();
                auto variantName = current();

                if (auto method = parseFunctionDefinition(true)) {
                    setBlockCommentToken(comment, method);
                    methods.push_back(std::move(method.value()));
                    continue;
                }

                if (!consume(Token::IDENTIFIER))
                    break;
                ast::UnionVariant variant(variantName);
                // parse tuple
                if (canConsume(Token::LEFT_CURLY)) {
                    variant.type = ast::UnionVariantType::TUPLE;
                    consume(Token::LEFT_CURLY);
                    while (auto rawType = parseRawType()) {
                        variant.associatedRawTypes.push_back(rawType.value());
                        tryConsume(Token::COMMA);
                    }
                    consume(Token::RIGHT_CURLY);
                } else if (canConsume(Token::OPEN_BRACE)) {
                    variant.type = ast::UnionVariantType::STRUCT;
                    consume(Token::OPEN_BRACE);
                    while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                        auto visibilityModifier = ast::VisibilityModifier::PUBLIC;

                        auto fieldName = current();
                        consume(Token::IDENTIFIER);
                        consume(Token::COLON);
                        auto type = parseRawType();
                        if (!type) {
                            m_messages.push_back(ParserMessasge{
                                .token = current(),
                                .message = "expected type after field name in struct declaration!"
                            });
                            return std::nullopt;
                        }

                        variant.fields.push_back(ast::StructField{
                            .visibilityModifier = visibilityModifier, .name = fieldName, .type = std::move(type.value())
                        });
                        tryConsume(Token::COMMA);
                    }
                    consume(Token::CLOSE_BRACE);
                }
                tryConsume(Token::COMMA);
                variants.push_back(variant);
            }
            consume(Token::CLOSE_BRACE);
            tryConsume(Token::SEMICOLON);
            return std::make_shared<ast::UnionDeclaration>(unionName, genericParams, variants, methods);
        }

        std::optional<std::shared_ptr<ast::ASTNode> > parseEnumDeclaration() {
            if (!canConsumeKeyWord("enum")) {
                return std::nullopt;
            }
            consumeKeyWord("enum");
            if (!canConsume(Token::IDENTIFIER)) {
                m_messages.push_back(ParserMessasge{
                    .token = current(),
                    .message = "expected enum name after 'enum'!"
                });
                return std::nullopt;
            }
            Token enumName = current();
            consume(Token::IDENTIFIER);
            consume(Token::OPEN_BRACE);
            std::vector<ast::EnumVariant> variants;
            while (!canConsume(Token::CLOSE_BRACE) && hasNext()) {
                if (!canConsume(Token::IDENTIFIER)) {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "expected variant name in enum declaration!"
                    });
                }
                auto variantName = current();
                consume(Token::IDENTIFIER);
                std::optional<std::shared_ptr<ast::ASTNode> > value = std::nullopt;
                if (tryConsume(Token::EQUAL)) {
                    if (!canConsume(Token::NUMBER)) {
                        m_messages.push_back(ParserMessasge{
                            .token = current(),
                            .message = "expected number after '=' in enum variant declaration!"
                        });
                        return std::nullopt;
                    }
                    // Currently we do not use the value, but we can extend this later
                    value = parseNumber();
                }
                variants.emplace_back(variantName, value);
                if (!tryConsume(Token::COMMA)) {
                    break;
                }
            }
            consume(Token::CLOSE_BRACE);
            tryConsume(Token::SEMICOLON);
            return std::make_shared<ast::EnumDeclaration>(enumName, variants);
        }

        [[nodiscard]] std::optional<Token> tryParseComment() {
            std::optional<Token> parsedBlockComment = std::nullopt;
            while (canConsume(Token::LINE_COMMENT) or canConsume(Token::BLOCK_COMMENT)) {
                if (tryConsume(Token::LINE_COMMENT)) {
                    continue;
                }
                Token blockToken = current();
                if (tryConsume(Token::BLOCK_COMMENT)) {
                    parsedBlockComment = blockToken;
                }
            }
            return parsedBlockComment;
        }

        [[nodiscard]] bool tryParseComment2() {
            while (canConsume(Token::LINE_COMMENT) or canConsume(Token::BLOCK_COMMENT)) {
                if (tryConsume(Token::LINE_COMMENT)) {
                    return true;
                }
                Token blockToken = current();
                if (tryConsume(Token::BLOCK_COMMENT)) {
                    return true;
                }
            }
            return false;
        }

        static void setBlockCommentToken(const std::optional<Token> &blockComment,
                                         const std::optional<std::shared_ptr<ast::ASTNode> > &astNode) {
            if (astNode and blockComment) {
                astNode.value()->setBlockCommentToken(blockComment.value());
            }
        }

        ParseResult parse() {
            auto module = std::make_shared<parser::Module>();
            while (!canConsume(Token::END_OF_FILE) && hasNext()) {
                auto parsedComment = tryParseComment();
                if (auto annotation = parseAnnotation()) {
                    m_pendingAnnotations.push_back(std::move(annotation.value()));
                } else if (auto functionDef = parseFunctionDefinition()) {
                    setBlockCommentToken(parsedComment, functionDef);
                    module->functions.push_back(std::move(functionDef.value()));
                } else if (auto varDecl = parseVariableDeclaration()) {
                    module->nodes.push_back(std::move(varDecl.value()));
                } else if (auto externType = parseExternType()) {
                    module->externTypes.push_back(std::move(externType.value()));
                } else if (auto typeDefinition = parseTypeDefinition()) {
                    setBlockCommentToken(parsedComment, typeDefinition);
                    module->nodes.push_back(std::move(typeDefinition.value()));
                } else if (auto externFnDefinition = parseExternFunctionDefinition()) {
                    setBlockCommentToken(parsedComment, externFnDefinition);
                    module->functions.push_back(std::move(externFnDefinition.value()));
                } else if (auto ifMacro = parseIfMacro(true)) {
                    module->nodes.push_back(std::move(ifMacro.value()));
                } else if (auto useModule = parseUseModule()) {
                    module->useModuleNodes.push_back(std::move(useModule.value()));
                } else if (auto structDecl = parseStructDeclaration()) {
                    setBlockCommentToken(parsedComment, structDecl);
                    module->nodes.push_back(std::move(structDecl.value()));
                } else if (auto interfaceDef = parseInterfaceDeclaration()) {
                    setBlockCommentToken(parsedComment, interfaceDef);
                    module->nodes.push_back(std::move(std::move(interfaceDef.value())));
                } else if (auto enumDecl = parseEnumDeclaration()) {
                    setBlockCommentToken(parsedComment, enumDecl);
                    module->nodes.push_back(std::move(enumDecl.value()));
                } else if (auto taggedUnion = parseTaggedUnion()) {
                    setBlockCommentToken(parsedComment, taggedUnion);
                    module->nodes.push_back(std::move(taggedUnion.value()));
                } else {
                    m_messages.push_back(ParserMessasge{
                        .token = current(),
                        .message = "unexpected token found in toplevel statement " +
                                   std::string(magic_enum::enum_name(current().type)) + "!"
                    });
                    next();
                }
            }

            return ParseResult{
                .module = module,
                .messages = m_messages
            };
        }

    private:
        Token next() {
            if (hasNext())
                ++m_current;
            return current();
        }

        Token &current() {
            return m_tokens[m_current];
        }

        bool consume(const Token::Type Token) {
            if (canConsume(Token)) {
                ++m_current;
                return true;
            }

            m_messages.push_back(ParserMessasge{

                .token = m_tokens.at(m_current),
                .message = "expected token '" + std::string(magic_enum::enum_name(Token)) + "' but found " +
                           std::string(magic_enum::enum_name(m_tokens[m_current].type)) + "!"
            });

            return false;
        }

        bool tryConsume(const Token::Type Token) {
            if (canConsume(Token)) {
                ++m_current;
                return true;
            }
            return false;
        }

        [[nodiscard]] bool hasNext() const {
            return m_current < m_tokens.size() - 1;
        }

        [[nodiscard]] bool canConsume(const Token::Type Token) const {
            return canConsume(Token, 0);;
        }

        [[nodiscard]] bool canConsume(const Token::Type Token, const size_t next) const {
            return hasNext() && m_tokens[m_current + next].type == Token;
        }

        bool consumeKeyWord(const std::string &keyword) {
            if (tryConsumeKeyWord(keyword)) {
                return true;
            }
            m_messages.push_back(ParserMessasge{
                .token = m_tokens[m_current],
                .message = "expected keyword '" + keyword + "' but found " +
                           std::string(m_tokens[m_current].lexical()) + "!"
            });
            return false;
        }

        bool consumeMacro(const std::string &keyword) {
            if (tryConsumeMacro(keyword)) {
                return true;
            }
            m_messages.push_back(ParserMessasge{
                .token = m_tokens[m_current],
                .message = "expected macro '" + keyword + "' but found " +
                           std::string(m_tokens[m_current].lexical()) + "!"
            });
            return false;
        }

        bool tryConsumeKeyWord(const std::string &keyword) {
            if (canConsumeKeyWord(keyword)) {
                next();
                return true;
            }
            return false;
        }

        bool tryConsumeMacro(const std::string &keyword) {
            if (canConsumeMacro(keyword)) {
                next();
                return true;
            }
            return false;
        }

        [[nodiscard]] bool canConsumeKeyWord(const std::string &keyword, const size_t next) const {
            return canConsume(Token::KEYWORD, next) && m_tokens[m_current + next].lexical() == keyword;
        }

        [[nodiscard]] bool canConsumeMacro(const std::string &keyword, const size_t next = 0) const {
            return canConsume(Token::MACRO_KEYWORD, next) && m_tokens[m_current + next].lexical() == keyword;
        }

        [[nodiscard]] bool canConsumeKeyWord(const std::string &keyword) const {
            return canConsumeKeyWord(keyword, 0);
        }
    };

    std::optional<std::pair<Module *, ast::FunctionDefinitionBase *> > Module::findFunctionsByName(
        const std::string &path,
        const std::string &name) const {
        std::optional<std::string> resolvedAlias = this->aliasName.has_value()
                                                       ? std::make_optional(this->aliasName.value() + "::")
                                                       : std::nullopt;
        for (const auto &f: functions) {
            if (f->functionName() == name and (
                    f->modulePathName() == path or f->modulePathName() == modulePathName()
                    or (resolvedAlias and path == resolvedAlias.value())
                    or (path.empty() and !resolvedAlias)
                )) {
                return std::make_pair(const_cast<Module *>(this), f.get());
            }
        }

        for (const auto &m: modules) {
            std::optional<std::string> aliasName2 = m->aliasName.has_value()
                                                        ? std::make_optional(m->aliasName.value() + "::")
                                                        : std::nullopt;
            if (m->modulePathName() == path or (aliasName2 and path == aliasName2.value())
                or (path.empty() and !aliasName2)
            ) {
                for (const auto &node: m->functions) {
                    if (node->functionName() == name) {
                        return std::make_pair(const_cast<Module *>(m.get()), node.get());
                    }
                }
            }
        }

        return std::nullopt;
    }

    std::optional<std::pair<ast::ASTNode *, ast::ASTNode *> > Module::getNodeByToken(
        const Token &token) const {
        for (auto &node: nodes) {
            if (auto result = node->getNodeByToken(token)) {
                return std::make_pair(node.get(), result.value());
            }
        }
        for (auto &func: functions) {
            if (auto result = func->getNodeByToken(token)) {
                return std::make_pair(func.get(), result.value());
            }
        }
        return std::nullopt;
    }

    std::vector<std::shared_ptr<Module> > Module::findModulesByPathStart(const std::vector<Token> &pathTokens) const {
        std::vector<std::shared_ptr<Module> > result;
        for (const auto &mod: modules) {
            bool matches = true;
            if (pathTokens.size() == 1 && mod->aliasName.has_value()) {
                if (mod->aliasName.value() == pathTokens[0].lexical()) {
                    result.push_back(mod);
                    continue;
                }
            }
            const auto &modulePath = mod->modulePath();
            if (modulePath.size() < pathTokens.size()) {
                continue;
            }
            for (size_t i = 0; i < pathTokens.size(); ++i) {
                if (modulePath[i].lexical() != pathTokens[i].lexical()) {
                    matches = false;
                    break;
                }
            }
            if (matches) {
                result.push_back(mod);
            }
        }
        return result;
    }

    std::optional<ast::ASTNode *> Module::getDeclarationByType(const std::shared_ptr<types::VariableType> &type) const {
        for (const auto &module: modules) {
            if (const auto result = module->getDeclarationByType(type)) {
                return result;
            }
        }
        for (const auto &node: nodes) {
            if (const auto structDecl = dynamic_cast<ast::StructDeclaration *>(node.get())) {
                if (structDecl->expressionType() && structDecl->expressionType().value() == type) {
                    return node.get();
                }
            } else if (const auto enumDecl = dynamic_cast<ast::EnumDeclaration *>(node.get())) {
                if (enumDecl->expressionType() && enumDecl->expressionType().value() == type) {
                    return node.get();
                }
            }
        }
        return std::nullopt;
    }

    void Module::dumpAst(const printer::PrintSettings &settings, std::ostream &ostream) const {
        printer::ASTPrinter printer(ostream, settings);
        const auto rootNode = printer::PrintNode{printer, 0};
        SourceLocation location;
        auto moduleNode = rootNode.print("Module", this->modName, location);
        for (const auto &node: nodes) {
            node->printNode(moduleNode);
        }
        for (const auto &function: functions) {
            function->printNode(moduleNode);
        }
    }

    Module::Module(const Module &other) {
        m_modulePath = other.m_modulePath;
        aliasName = other.aliasName;
        modName = other.modName;
        isTypeChecked = other.isTypeChecked;
        sourceFilePath = other.sourceFilePath;
        // Deep copy of nodes
        nodes.reserve(other.nodes.size());
        for (const auto &node: other.nodes) {
            nodes.push_back(node);
        }
        // Deep copy of externTypes
        externTypes.reserve(other.externTypes.size());
        for (const auto &extType: other.externTypes) {
            externTypes.push_back(extType);
        }
        // Deep copy of functions
        functions.reserve(other.functions.size());
        for (const auto &func: other.functions) {
            functions.push_back(func);
        }
        // Deep copy of useModuleNodes
        useModuleNodes.reserve(other.useModuleNodes.size());
        for (const auto &useNode: other.useModuleNodes) {
            useModuleNodes.push_back(useNode);
        }
        // Deep copy of sub-modules
        modules.reserve(other.modules.size());
        for (const auto &mod: other.modules) {
            modules.push_back(std::make_shared<Module>(*mod));
        }
    }

    ParseResult parse_tokens(const std::vector<Token> &tokens) {
        Parser parser(tokens);
        return parser.parse();
    }
}
