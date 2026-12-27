#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class FieldAccess final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessNode;

        std::optional<std::shared_ptr<types::VariableType> > m_structType = std::nullopt;

    public:
        explicit FieldAccess(Token name, std::shared_ptr<ASTNode> accessNode);

        [[nodiscard]] const Token &fieldName() const;

        [[nodiscard]] ASTNode *accessNode() const;

        ~FieldAccess() override;

        FieldAccess(FieldAccess &&) noexcept;

        FieldAccess(const FieldAccess &) = delete;

        FieldAccess &operator=(FieldAccess &&) = delete;

        FieldAccess &operator=(const FieldAccess &) = delete;

        [[nodiscard]] const std::optional<std::shared_ptr<types::VariableType> > &structType() const;

        void setStructType(std::shared_ptr<types::VariableType> type);

        [[nodiscard]] bool constant() const override;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
