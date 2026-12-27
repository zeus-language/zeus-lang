#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class VariableAccess final : public ASTNode {
    private:
        bool m_constant = false;

    public:
        explicit VariableAccess(Token name);

        ~VariableAccess() override;

        VariableAccess(VariableAccess &&);

        VariableAccess(const VariableAccess &) = delete;

        VariableAccess &operator=(VariableAccess &&) = delete;

        VariableAccess &operator=(const VariableAccess &) = delete;

        void setConstant(const bool constant);

        [[nodiscard]] bool constant() const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
