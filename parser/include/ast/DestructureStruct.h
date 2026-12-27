#pragma once

#include "ASTNode.h"

namespace ast {
    class DestructureStruct : public ast::ASTNode {
        Token m_variantName;
        std::vector<Token> m_memberNames;
        ast::ASTNode *m_accessNode = nullptr;

    public:
        explicit DestructureStruct(const Token &token, const Token &variantName, const std::vector<Token> &memberNames);

        ~DestructureStruct() override;

        DestructureStruct(DestructureStruct &&) noexcept;

        DestructureStruct(const DestructureStruct &) = delete;

        DestructureStruct &operator=(DestructureStruct &&) = delete;

        DestructureStruct &operator=(const DestructureStruct &) = delete;

        [[nodiscard]] Token variantName() const;

        void setAccessNode(ast::ASTNode *accessNode);

        [[nodiscard]] ast::ASTNode *accessNode() const;

        [[nodiscard]] const std::vector<Token> &memberNames() const;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
