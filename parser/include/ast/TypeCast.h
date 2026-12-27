#pragma once
#include "ASTNode.h"

namespace ast {
    struct RawType;

    class TypeCast : public ASTNode {
        std::shared_ptr<ASTNode> m_value;
        std::shared_ptr<RawType> m_type;

    public:
        TypeCast(const Token &token, std::shared_ptr<RawType> type,
                 std::shared_ptr<ASTNode> value);

        ~TypeCast() override;

        TypeCast(TypeCast &&) noexcept;

        TypeCast(const TypeCast &) = delete;

        TypeCast &operator=(TypeCast &&) = delete;

        TypeCast &operator=(const TypeCast &) = delete;

        [[nodiscard]] RawType *rawType() const;

        [[nodiscard]] ASTNode *value() const;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        [[nodiscard]] bool constant() const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
