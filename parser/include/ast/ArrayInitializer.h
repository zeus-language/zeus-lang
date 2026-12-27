#pragma once
#include "ASTNode.h"

namespace ast {
    class ArrayInitializer final : public ASTNode {
    private:
        std::vector<std::shared_ptr<ast::ASTNode> > m_elements;

    public:
        ArrayInitializer(Token token, std::vector<std::shared_ptr<ast::ASTNode> > elements);

        ~ArrayInitializer() override;

        ArrayInitializer(ArrayInitializer &&) noexcept;

        ArrayInitializer(const ArrayInitializer &) = delete;

        ArrayInitializer &operator=(ArrayInitializer &&) = delete;

        ArrayInitializer &operator=(const ArrayInitializer &) = delete;

        [[nodiscard]] const std::vector<std::shared_ptr<ast::ASTNode> > &elements() const;

        [[nodiscard]] bool constant() const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
