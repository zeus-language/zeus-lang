#pragma once
#include "ASTNode.h"
#include "VariableDeclaration.h"

namespace ast {
    enum class EnumVariantType {
        UNIT,
        TUPLE,
        STRUCT,
    };

    struct EnumVariant {
        Token name;
        EnumVariantType type = EnumVariantType::UNIT;
        std::optional<std::shared_ptr<ast::ASTNode> > value = std::nullopt;
        std::vector<std::shared_ptr<RawType> > associatedRawTypes; // for TUPLE
        std::vector<VariableDeclaration> fields; // for STRUCT
        EnumVariant(Token name, std::optional<std::shared_ptr<ast::ASTNode> > value);

        EnumVariant(Token name, EnumVariantType type, std::optional<std::shared_ptr<ast::ASTNode> > value,
                    std::vector<std::shared_ptr<RawType> > associatedRawTypes, std::vector<VariableDeclaration> fields);

        EnumVariant(EnumVariant &&) noexcept;

        EnumVariant(const EnumVariant &other);
    };

    class EnumDeclaration final : public ASTNode {
    private:
        std::vector<EnumVariant> m_variants;

    public:
        explicit EnumDeclaration(Token name, std::vector<EnumVariant> variants);

        ~EnumDeclaration() override;

        EnumDeclaration(EnumDeclaration &&) noexcept;

        EnumDeclaration(const EnumDeclaration &) = delete;

        EnumDeclaration &operator=(EnumDeclaration &&) = delete;

        EnumDeclaration &operator=(const EnumDeclaration &) = delete;

        [[nodiscard]] const std::vector<EnumVariant> &variants() const;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
