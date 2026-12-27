#include "ast/StructInitialization.h"

ast::StructInitialization::StructInitialization(Token name, const std::shared_ptr<RawType> &type,
                                                std::vector<StructInitField> fields,
                                                std::optional<Token> unionName) : ASTNode(std::move(name)),
    m_fields(std::move(fields)),
    m_unionName(std::move(unionName)),
    m_type(type) {
}

ast::StructInitialization::~StructInitialization() = default;

ast::StructInitialization::StructInitialization(StructInitialization &&) noexcept = default;

const std::vector<ast::StructInitField> &ast::StructInitialization::fields() const { return m_fields; }

std::string ast::StructInitialization::structName() const {
    return m_type->fullTypeName();
}

std::shared_ptr<ast::RawType> &ast::StructInitialization::rawType() {
    return m_type;
}

std::optional<Token> &ast::StructInitialization::unionName() {
    return m_unionName;
}

std::shared_ptr<ast::ASTNode> ast::StructInitialization::clone() {
    std::vector<StructInitField> fieldsClone;
    fieldsClone.reserve(m_fields.size());
    for (const auto &field: m_fields) {
        fieldsClone.push_back(StructInitField{
            .name = field.name,
            .value = field.value->clone(),
        });
    }
    std::optional<Token> unionName = m_unionName;

    auto cloneNode = std::make_shared<StructInitialization>(expressionToken(),
                                                            m_type->clone(),
                                                            std::move(fieldsClone), unionName);
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::StructInitialization::printNode(printer::PrintNode &parentNode) {
    const auto baseNode = parentNode.print("StructInitialization", expressionToken().lexical(),
                                           expressionToken().source_location, expressionType());
    for (const auto &[name, value]: m_fields) {
        auto fieldNode = baseNode.print("FieldInitialization", name.lexical(), name.source_location);
        value->printNode(fieldNode);
    }
    return baseNode;
}
