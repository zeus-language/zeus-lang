#pragma once
#include <memory>

#include "ASTNode.h"
#include "BlockNode.h"

namespace ast {
    class IfCondition final : public ASTNode {
        std::shared_ptr<ASTNode> m_condition;
        std::shared_ptr<BlockNode> m_ifBlock;
        std::optional<std::shared_ptr<BlockNode> > m_elseBlock;

    public:
        IfCondition(Token token, std::shared_ptr<ASTNode> condition, std::shared_ptr<BlockNode> ifBlock,
                    std::optional<std::shared_ptr<BlockNode> > elseBlock);

        ~IfCondition() override = default;

        [[nodiscard]] ASTNode *condition() const { return m_condition.get(); }

        [[nodiscard]] BlockNode *ifBlock() const { return m_ifBlock.get(); }

        [[nodiscard]] std::optional<BlockNode *> elseBlock() const {
            return m_elseBlock.has_value() ? std::make_optional<BlockNode *>(m_elseBlock->get()) : std::nullopt;
        }

        IfCondition(IfCondition &&) = default;

        IfCondition(const IfCondition &) = delete;

        IfCondition &operator=(IfCondition &&) = delete;

        IfCondition &operator=(const IfCondition &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        [[nodiscard]] bool hasReturnStatement() const override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
