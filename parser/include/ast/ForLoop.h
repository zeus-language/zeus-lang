#pragma once
#include "ASTNode.h"
#include "BlockNode.h"

namespace ast {
    class ForLoop final : public ASTNode {
    private:
        Token m_iterator;
        std::shared_ptr<ASTNode> m_range;
        bool m_isConstant;
        std::shared_ptr<BlockNode> m_block;

    public:
        ForLoop(Token forToken, Token iterator, std::shared_ptr<ASTNode> rangeStart,
                const bool isConstant, std::shared_ptr<BlockNode> body);

        ~ForLoop() override;

        ForLoop(ForLoop &&);

        ForLoop(const ForLoop &) = delete;

        ForLoop &operator=(ForLoop &&) = delete;

        ForLoop &operator=(const ForLoop &) = delete;

        [[nodiscard]] Token iteratorToken() const;

        [[nodiscard]] ASTNode *range() const;

        [[nodiscard]] bool isConstant() const;

        [[nodiscard]] BlockNode *block() const;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
