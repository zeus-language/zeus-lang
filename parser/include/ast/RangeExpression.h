#pragma once
#include "ASTNode.h"

namespace ast {
    class RangeExpression final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_start;
        std::shared_ptr<ASTNode> m_end;
        bool m_is_inclusive = false;

    public:
        explicit RangeExpression(Token name, std::shared_ptr<ASTNode> start,
                                 std::shared_ptr<ASTNode> end, const bool is_inclusive);

        ~RangeExpression() override;

        RangeExpression(RangeExpression &&);

        RangeExpression(const RangeExpression &) = delete;

        RangeExpression &operator=(RangeExpression &&) = delete;

        RangeExpression &operator=(const RangeExpression &) = delete;

        [[nodiscard]] ASTNode *start() const;

        [[nodiscard]] ASTNode *end() const;

        [[nodiscard]] bool constant() const override;

        [[nodiscard]] bool isInclusive() const;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
