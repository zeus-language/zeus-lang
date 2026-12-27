//
// Created by stefan on 29.08.25.
//

#pragma once

#include <memory>
#include <optional>
#include <variant>

#include "ASTNode.h"
#include "VariableDeclaration.h"
#include "lexer/Lexer.h"

namespace ast {
    enum class NumberType {
        INTEGER,
        FLOAT,
        DOUBLE,
        CHAR,
        BOOLEAN,
        NULLPTR,
        HEX_NUMBER,
        OCT_NUMBER,
        BIN_NUMBER
    };

    typedef std::variant<int64_t, uint64_t, double, float, bool> NumberValue;

    NumberValue parseNumber(const std::string &lexical, NumberType type);

    class NumberConstant final : public ASTNode {
        NumberValue m_value;
        NumberType m_numberType;
        std::shared_ptr<RawType> m_type = nullptr;

    public:
        explicit NumberConstant(Token constant, NumberType numberType);

        explicit NumberConstant(Token constant, NumberType numberType, const std::shared_ptr<RawType> &type);

        [[nodiscard]] NumberType numberType() const { return m_numberType; }
        [[nodiscard]] NumberValue value() const { return m_value; }

        [[nodiscard]] bool constant() const override {
            return true;
        }


        [[nodiscard]] std::optional<RawType *> rawType() const {
            return (m_type != nullptr) ? std::make_optional(m_type.get()) : std::nullopt;
        }

        ~NumberConstant() override = default;

        [[nodiscard]] size_t numBits() const;

        NumberConstant(NumberConstant &&) = default;

        NumberConstant(const NumberConstant &) = delete;

        NumberConstant &operator=(NumberConstant &&) = delete;

        NumberConstant &operator=(const NumberConstant &) = delete;

        std::shared_ptr<ASTNode> clone() override {
            auto cloneNode = std::make_shared<NumberConstant>(expressionToken(), m_numberType);
            if (expressionType())
                cloneNode->setExpressionType(expressionType().value());
            return std::move(cloneNode);
        }

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
