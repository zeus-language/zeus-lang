#pragma once
#include "ASTNode.h"

namespace ast {
    class ArrayRepeatInitializer final : public ASTNode {
    private:
        std::shared_ptr<ast::ASTNode> m_value;
        std::shared_ptr<ast::ASTNode> m_count;

    public:
        ArrayRepeatInitializer(Token token, std::shared_ptr<ast::ASTNode> value,
                               std::shared_ptr<ast::ASTNode> count);

        ~ArrayRepeatInitializer() override;

        ArrayRepeatInitializer(ArrayRepeatInitializer &&);

        ArrayRepeatInitializer(const ArrayRepeatInitializer &) = delete;

        ArrayRepeatInitializer &operator=(ArrayRepeatInitializer &&) = delete;

        ArrayRepeatInitializer &operator=(const ArrayRepeatInitializer &) = delete;

        [[nodiscard]] ASTNode *value() const;

        [[nodiscard]] ASTNode *count() const;

        [[nodiscard]] bool constant() const override;

        std::shared_ptr<ASTNode> clone() override;
    };
}
