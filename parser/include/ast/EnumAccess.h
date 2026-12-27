#pragma once
#include "ASTNode.h"

namespace ast {
    class EnumAccess final : public ASTNode {
    private:
        Token m_variantName;

    public:
        explicit EnumAccess(Token enumName, Token variantName);

        ~EnumAccess() override;

        EnumAccess(EnumAccess &&);

        EnumAccess(const EnumAccess &) = delete;

        EnumAccess &operator=(EnumAccess &&) = delete;

        EnumAccess &operator=(const EnumAccess &) = delete;

        [[nodiscard]] Token variantName() const;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
