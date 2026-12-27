#pragma once
#include <vector>

#include "ASTNode.h"
#include "VariableDeclaration.h"

namespace ast {
    struct StructField {
        VisibilityModifier visibilityModifier;
        Token name;
        std::shared_ptr<RawType> type;
    };

    class StructDeclaration final : public ASTNode {
    private:
        std::vector<Token> m_interfaceNames;
        std::vector<StructField> m_fields;
        std::vector<std::shared_ptr<ast::FunctionDefinition> > m_methods;
        std::vector<Token> m_genericParams;

    public:
        StructDeclaration(Token name, std::vector<StructField> fields,
                          std::vector<std::shared_ptr<ast::FunctionDefinition> > methods,
                          std::vector<Token> interfaceNames,
                          const std::vector<Token> &genericParams);

        ~StructDeclaration() override;

        std::vector<Token> &interfaceNames();

        StructDeclaration(StructDeclaration &&) noexcept;

        StructDeclaration(const StructDeclaration &) = delete;

        StructDeclaration &operator=(StructDeclaration &&) = delete;

        StructDeclaration &operator=(const StructDeclaration &) = delete;

        [[nodiscard]] const std::vector<StructField> &fields() const;

        std::vector<std::shared_ptr<ast::FunctionDefinition> > &methods();

        [[nodiscard]] const std::vector<Token> &genericParams() const;

        std::shared_ptr<ASTNode> clone() override;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
