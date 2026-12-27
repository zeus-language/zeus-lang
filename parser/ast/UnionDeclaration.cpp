#include "ast/UnionDeclaration.h"

#include "ast/FunctionDefinition.h"


ast::UnionVariant::UnionVariant(Token name) : name(std::move(name)) {
}

ast::UnionVariant::UnionVariant(Token name, const UnionVariantType type,
                                std::vector<std::shared_ptr<RawType> > associatedRawTypes,
                                std::vector<StructField> fields)
    : name(std::move(name)), type(type),
      associatedRawTypes(std::move(associatedRawTypes)), fields(std::move(fields)) {
}


ast::UnionVariant::UnionVariant(UnionVariant &&) noexcept = default;

ast::UnionVariant::UnionVariant(const UnionVariant &other) : name(other.name), type(other.type) {
    this->name = other.name;
    this->type = other.type;
    for (const auto &rawType: other.associatedRawTypes) {
        this->associatedRawTypes.push_back(rawType->clone());
    }
    for (const auto &field: other.fields) {
        this->fields.push_back(field);
    }
}

ast::UnionDeclaration::UnionDeclaration(Token name, std::vector<Token> genericArguments,
                                        std::vector<UnionVariant> variants,
                                        const std::vector<std::shared_ptr<ast::FunctionDefinition> > &
                                        methods) : ASTNode(std::move(name)),
                                                   m_variants(std::move(variants)),
                                                   m_genericArguments(
                                                       std::move(genericArguments)), m_methods(methods) {
}

ast::UnionDeclaration::~UnionDeclaration() = default;

ast::UnionDeclaration::UnionDeclaration(UnionDeclaration &&) noexcept = default;

const std::vector<ast::UnionVariant> &ast::UnionDeclaration::variants() const { return m_variants; }

const std::vector<Token> &ast::UnionDeclaration::genericParams() const { return m_genericArguments; }

std::vector<std::shared_ptr<ast::FunctionDefinition> > &ast::UnionDeclaration::methods() { return m_methods; }

std::optional<ast::ASTNode *> ast::UnionDeclaration::getNodeByToken(const Token &token) const {
    if (expressionToken() == token) {
        return const_cast<UnionDeclaration *>(this);
    }
    for (const auto &field: m_variants) {
        if (field.name == token) {
            return const_cast<UnionDeclaration *>(this);
        }
    }
    for (const auto &method: m_methods) {
        if (const auto result = method->getNodeByToken(token)) {
            return result;
        }
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::UnionDeclaration::clone() {
    std::vector<UnionVariant> variants;
    for (const auto &variant: m_variants) {
        variants.emplace_back(variant);
    }
    std::vector<Token> genericArguments(m_genericArguments);
    std::vector<std::shared_ptr<ast::FunctionDefinition> > methodsClone;
    methodsClone.reserve(m_methods.size());
    for (const auto &method: m_methods) {
        methodsClone.push_back(method->cloneFunction2());
    }
    auto node = std::make_shared<UnionDeclaration>(expressionToken(), std::move(genericArguments),
                                                   std::move(variants),
                                                   std::move(methodsClone));
    if (expressionType())
        node->setExpressionType(expressionType().value());
    return std::move(node);
}

printer::PrintNode ast::UnionDeclaration::printNode(printer::PrintNode &parentNode) {
    auto declNode = parentNode.print("UnionDeclaration", expressionToken().lexical(),
                                     expressionToken().source_location, expressionType());

    for (const auto &field: m_variants) {
        auto fieldNode = declNode.print("VariantDeclaration", field.name.lexical(), field.name.source_location);
        switch (field.type) {
            case UnionVariantType::UNIT:
                break;
            case UnionVariantType::TUPLE: {
                for (auto &f: field.associatedRawTypes) {
                    std::ignore = fieldNode.print("TypeDeclaration", f->fullTypeName(), f->typeToken.source_location);
                }
                break;
            }
            case UnionVariantType::STRUCT: {
                for (auto &f: field.fields) {
                    std::ignore = fieldNode.print("FieldDeclaration", f.name.lexical(), f.name.source_location);
                }
                break;
            }
        }
    }
    for (const auto &method: methods()) {
        method->printNode(declNode);
    }
    return declNode;
}
