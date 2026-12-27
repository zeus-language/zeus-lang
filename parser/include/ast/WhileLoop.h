#pragma once
#include "ASTNode.h"
#include "BlockNode.h"

namespace ast {
    class WhileLoop final : public ASTNode {
        std::shared_ptr<BlockNode> m_block;
        std::shared_ptr<ASTNode> m_condition;

    public:
        WhileLoop(Token whileToken, std::shared_ptr<ASTNode> condition,
                  std::shared_ptr<BlockNode> block) : ASTNode(std::move(whileToken), NodeType::WHILE_LOOP),
                                                      m_block(std::move(block)),
                                                      m_condition(std::move(condition)) {
        }

        ~WhileLoop() override;

        [[nodiscard]] ASTNode *condition() const;

        [[nodiscard]] BlockNode *block() const { return m_block.get(); }

        WhileLoop(WhileLoop &&) noexcept;

        WhileLoop(const WhileLoop &) = delete;

        WhileLoop &operator=(WhileLoop &&) = delete;

        WhileLoop &operator=(const WhileLoop &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
