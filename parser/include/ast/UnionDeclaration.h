#pragma once
#include "ASTNode.h"
#include "VariableDeclaration.h"
#include "ast/StructDeclaration.h"

namespace ast {
    enum class UnionVariantType {
        UNIT,
        TUPLE,
        STRUCT,
    };

    struct UnionVariant {
        Token name;
        UnionVariantType type = UnionVariantType::UNIT;
        std::vector<std::shared_ptr<RawType> > associatedRawTypes; // for TUPLE
        std::vector<StructField> fields; // for STRUCT
        UnionVariant(Token name);

        UnionVariant(Token name, const UnionVariantType type,
                     std::vector<std::shared_ptr<RawType> > associatedRawTypes,
                     std::vector<StructField> fields);

        UnionVariant(UnionVariant &&) noexcept;

        UnionVariant(const UnionVariant &other);
    };

    class UnionDeclaration final : public ASTNode {
    private:
        std::vector<UnionVariant> m_variants;
        std::vector<Token> m_genericArguments;
        std::vector<std::shared_ptr<ast::FunctionDefinition> > m_methods;

    public:
        explicit UnionDeclaration(Token name, std::vector<Token> genericArguments,
                                  std::vector<UnionVariant> variants,
                                  const std::vector<std::shared_ptr<ast::FunctionDefinition> > &
                                  methods);

        ~UnionDeclaration() override;

        UnionDeclaration(UnionDeclaration &&) noexcept;

        UnionDeclaration(const UnionDeclaration &) = delete;

        UnionDeclaration &operator=(UnionDeclaration &&) = delete;

        UnionVariantType &operator=(const UnionDeclaration &) = delete;

        [[nodiscard]] const std::vector<UnionVariant> &variants() const;

        [[nodiscard]] const std::vector<Token> &genericParams() const;

        std::vector<std::shared_ptr<ast::FunctionDefinition> > &methods();

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
