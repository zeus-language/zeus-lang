#include "ast/EnumDeclaration.h"

ast::EnumVariant::EnumVariant(Token name, std::optional<std::shared_ptr<ast::ASTNode> > value) : name(std::move(name)),
    type(EnumVariantType::UNIT), value(std::move(value)) {
}

ast::EnumVariant::EnumVariant(Token name, EnumVariantType type, std::optional<std::shared_ptr<ast::ASTNode> > value,
                              std::vector<std::shared_ptr<RawType> > associatedRawTypes,
                              std::vector<VariableDeclaration> fields) : name(std::move(name)), type(type),
                                                                         value(std::move(value)),
                                                                         associatedRawTypes(
                                                                             std::move(associatedRawTypes)),
                                                                         fields(std::move(fields)) {
}

ast::EnumVariant::EnumVariant(EnumVariant &&) noexcept = default;

ast::EnumVariant::EnumVariant(const EnumVariant &other) : name(other.name), type(other.type) {
    this->name = other.name;
    this->type = other.type;
    this->value = other.value
                      ? std::make_optional<std::shared_ptr<ast::ASTNode> >(other.value.value()->clone())
                      : std::nullopt;
    for (const auto &rawType: other.associatedRawTypes) {
        this->associatedRawTypes.push_back(rawType->clone());
    }
    for (const auto &field: other.fields) {
        this->fields.push_back(field.copy());
    }
}

ast::EnumDeclaration::EnumDeclaration(Token name, std::vector<EnumVariant> variants) : ASTNode(std::move(name)),
    m_variants(std::move(variants)) {
}

ast::EnumDeclaration::~EnumDeclaration() = default;

ast::EnumDeclaration::EnumDeclaration(EnumDeclaration &&) noexcept = default;

const std::vector<ast::EnumVariant> &ast::EnumDeclaration::variants() const { return m_variants; }

std::shared_ptr<ast::ASTNode> ast::EnumDeclaration::clone() {
    std::vector<EnumVariant> variants;
    for (const auto &variant: m_variants) {
        variants.emplace_back(variant);
    }
    auto node = std::make_shared<EnumDeclaration>(expressionToken(), std::move(variants));
    if (expressionType())
        node->setExpressionType(expressionType().value());
    return std::move(node);
}

printer::PrintNode ast::EnumDeclaration::printNode(printer::PrintNode &parentNode) {
    auto declNode = parentNode.print("EnumDeclaration", expressionToken().lexical(),
                                     expressionToken().source_location, expressionType());

    for (const auto &field: m_variants) {
        std::ignore = declNode.print("VariantDeclaration", field.name.lexical(), field.name.source_location);
    }

    return declNode;
}
