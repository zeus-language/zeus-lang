#include "ast/EnumAccess.h"

ast::EnumAccess::EnumAccess(Token enumName, Token variantName) : ASTNode(std::move(enumName)),
                                                                 m_variantName(std::move(variantName)) {
}

ast::EnumAccess::~EnumAccess() = default;

ast::EnumAccess::EnumAccess(EnumAccess &&) = default;

Token ast::EnumAccess::variantName() const {
    return m_variantName;
}

std::shared_ptr<ast::ASTNode> ast::EnumAccess::clone() {
    auto cloneNode = std::make_shared<EnumAccess>(expressionToken(), m_variantName);
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::EnumAccess::printNode(printer::PrintNode &parentNode) {
    return parentNode.print("EnumAccess", expressionToken().lexical() + "::" + m_variantName.lexical(),
                            expressionToken().source_location,
                            expressionType());
}
