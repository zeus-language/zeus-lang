//
// Created by stefan on 29.08.25.
//

#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "OperatorNode.h"
#include "lexer/Lexer.h"

namespace ast {
    enum class BinaryOperator {
        ADD, SUB, MUL, DIV, MOD, POW, AND, OR, LEFT_SHIFT, RIGHT_SHIFT, NOT, UNARY_MINUS, XOR, INC, DEC
    };

    class BinaryExpression final : public OperatorNode {
    private:
        BinaryOperator m_operator;

    public:
        explicit BinaryExpression(Token name, BinaryOperator op,
                                  std::shared_ptr<ASTNode> rhs);

        explicit BinaryExpression(Token name, BinaryOperator op, std::shared_ptr<ASTNode> lhs,
                                  std::shared_ptr<ASTNode> rhs);

        ~BinaryExpression() override;

        [[nodiscard]] BinaryOperator binoperator() const;


        [[nodiscard]] std::string operatorFunctionName() const override;

        BinaryExpression(BinaryExpression &&) = delete;

        BinaryExpression(const BinaryExpression &) = delete;

        BinaryExpression &operator=(BinaryExpression &&) = delete;

        BinaryExpression &operator=(const BinaryExpression &) = delete;

        [[nodiscard]] bool constant() const override;


        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;


        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
