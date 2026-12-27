#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class ReferenceAccess final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessNode;

    public:
        explicit ReferenceAccess(Token name, std::shared_ptr<ASTNode> accessNode);

        [[nodiscard]] const Token &fieldName() const;

        [[nodiscard]] ASTNode *accessNode() const;

        [[nodiscard]] bool constant() const override;

        ~ReferenceAccess() override;

        ReferenceAccess(ReferenceAccess &&) noexcept;

        ReferenceAccess(const ReferenceAccess &) = delete;

        ReferenceAccess &operator=(ReferenceAccess &&) = delete;

        ReferenceAccess &operator=(const ReferenceAccess &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
