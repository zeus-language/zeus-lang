#pragma once

#include "ASTNode.h"

namespace ast {
    class DeferStatement : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_deferredNode;

    public:
        explicit DeferStatement(Token token, std::shared_ptr<ASTNode> deferredNode);

        ~DeferStatement() override;

        [[nodiscard]] ASTNode *deferredNode() const;

        std::shared_ptr<ASTNode> clone() override;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
