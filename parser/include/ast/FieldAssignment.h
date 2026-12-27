//
// Created by stefan on 29.08.25.
//

#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class FieldAssignment final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessNode;
        std::shared_ptr<ASTNode> m_expression;
        std::optional<std::shared_ptr<types::VariableType> > m_structType = std::nullopt;

    public:
        explicit FieldAssignment(Token name, std::shared_ptr<ASTNode> accessNode,
                                 std::shared_ptr<ASTNode> expression);


        [[nodiscard]] ASTNode *expression() const;

        [[nodiscard]] ASTNode *accessNode() const;

        ~FieldAssignment() override;

        FieldAssignment(FieldAssignment &&) noexcept;

        FieldAssignment(const FieldAssignment &) = delete;

        FieldAssignment &operator=(FieldAssignment &&) = delete;

        FieldAssignment &operator=(const FieldAssignment &) = delete;

        [[nodiscard]] std::optional<std::shared_ptr<types::VariableType> > structType() const;

        void setStructType(std::shared_ptr<types::VariableType> type);

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
