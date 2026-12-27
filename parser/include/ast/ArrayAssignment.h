//
// Created by stefan on 29.08.25.
//

#pragma once

#include <memory>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class ArrayAssignment final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessNode;
        std::shared_ptr<ASTNode> m_value;
        std::shared_ptr<ASTNode> m_index;
        std::shared_ptr<types::VariableType> m_arrayType = nullptr;

    public:
        explicit ArrayAssignment(Token name, std::shared_ptr<ASTNode> accessNode, std::shared_ptr<ASTNode> expression,
                                 std::shared_ptr<ASTNode> index);

        [[nodiscard]] ASTNode *index() const;

        [[nodiscard]] ASTNode *value() const;

        [[nodiscard]] ASTNode *accessNode() const;

        ~ArrayAssignment() override;

        [[nodiscard]] Token arrayToken() const;

        void setArrayType(const std::shared_ptr<types::VariableType> &arrayType);

        [[nodiscard]] std::shared_ptr<types::VariableType> arrayType() const;

        ArrayAssignment(ArrayAssignment &&) noexcept;

        ArrayAssignment(const ArrayAssignment &) = delete;

        ArrayAssignment &operator=(ArrayAssignment &&) = delete;

        ArrayAssignment &operator=(const ArrayAssignment &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
