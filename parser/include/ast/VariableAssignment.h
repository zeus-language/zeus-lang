//
// Created by stefan on 29.08.25.
//

#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class VariableAssignment final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_expression;

    public:
        explicit VariableAssignment(Token name, std::shared_ptr<ASTNode> expression);

        [[nodiscard]] ASTNode *expression() const {
            return m_expression.get();
        }

        ~VariableAssignment() override = default;

        VariableAssignment(VariableAssignment &&) = default;

        VariableAssignment(const VariableAssignment &) = delete;

        VariableAssignment &operator=(VariableAssignment &&) = delete;

        VariableAssignment &operator=(const VariableAssignment &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
