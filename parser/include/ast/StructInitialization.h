#pragma once
#include <vector>

#include "ASTNode.h"
#include "VariableDeclaration.h"

namespace ast {
    struct StructInitField {
        Token name;
        std::shared_ptr<ASTNode> value;
    };

    class StructInitialization final : public ASTNode {
    private:
        std::vector<StructInitField> m_fields;
        std::optional<Token> m_unionName;
        std::shared_ptr<RawType> m_type;

    public:
        StructInitialization(Token name, const std::shared_ptr<RawType> &type,
                             std::vector<StructInitField> fields,
                             std::optional<Token> unionName);

        ~StructInitialization() override;

        StructInitialization(StructInitialization &&) noexcept;

        StructInitialization(const StructInitialization &) = delete;

        StructInitialization &operator=(StructInitialization &&) = delete;

        StructInitialization &operator=(const StructInitialization &) = delete;

        [[nodiscard]] const std::vector<StructInitField> &fields() const;


        [[nodiscard]] std::string structName() const;

        [[nodiscard]] std::shared_ptr<RawType> &rawType();


        [[nodiscard]] std::optional<Token> &unionName();

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
}
