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
    enum class BinaryAssignmentOperator {
        ADD, SUB, MUL, DIV, MOD, POW, AND, OR, LEFT_SHIFT, RIGHT_SHIFT, NOT, UNARY_MINUS, XOR
    };

    class BinaryAssignmentExpression final : public OperatorNode {
    private:
        BinaryAssignmentOperator m_operator;

    public:
        explicit BinaryAssignmentExpression(Token name, BinaryAssignmentOperator op, std::shared_ptr<ASTNode> lhs,
                                            std::shared_ptr<ASTNode> rhs);

        ~BinaryAssignmentExpression() override;

        [[nodiscard]] BinaryAssignmentOperator binoperator() const;


        [[nodiscard]] std::string operatorFunctionName() const override;

        BinaryAssignmentExpression(BinaryAssignmentExpression &&) = delete;

        BinaryAssignmentExpression(const BinaryAssignmentExpression &) = delete;

        BinaryAssignmentExpression &operator=(BinaryAssignmentExpression &&) = delete;

        BinaryAssignmentExpression &operator=(const BinaryAssignmentExpression &) = delete;

        [[nodiscard]] bool constant() const override;


        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;


        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
