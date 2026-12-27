#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class ArrayAccess final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessExpression;
        std::shared_ptr<ASTNode> m_indexExpression;

        std::optional<std::shared_ptr<types::VariableType> > m_arrayType = std::nullopt;

    public:
        explicit ArrayAccess(Token name, std::shared_ptr<ASTNode> accessExpression,
                             std::shared_ptr<ASTNode> indexExpression);

        [[nodiscard]] ASTNode *index() const;

        [[nodiscard]] ASTNode *accessExpression() const;

        ~ArrayAccess() override;

        ArrayAccess(ArrayAccess &&) noexcept;

        ArrayAccess(const ArrayAccess &) = delete;

        ArrayAccess &operator=(ArrayAccess &&) = delete;

        ArrayAccess &operator=(const ArrayAccess &) = delete;

        [[nodiscard]] std::optional<std::shared_ptr<types::VariableType> > arrayType() const;

        void setArrayType(std::shared_ptr<types::VariableType> type);

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
