#include "ast/ArrayAccess.h"

ast::ArrayAccess::ArrayAccess(Token name, std::shared_ptr<ASTNode> accessExpression,
                              std::shared_ptr<ASTNode> indexExpression) : ASTNode(std::move(name)),
                                                                          m_accessExpression(
                                                                              std::move(accessExpression)),
                                                                          m_indexExpression(
                                                                              std::move(indexExpression)) {
}

ast::ASTNode *ast::ArrayAccess::index() const {
    return m_indexExpression.get();
}

ast::ASTNode *ast::ArrayAccess::accessExpression() const {
    return m_accessExpression.get();
}

ast::ArrayAccess::~ArrayAccess() = default;

ast::ArrayAccess::ArrayAccess(ArrayAccess &&) noexcept = default;

std::optional<std::shared_ptr<types::VariableType> > ast::ArrayAccess::arrayType() const {
    return m_arrayType;
}

void ast::ArrayAccess::setArrayType(std::shared_ptr<types::VariableType> type) {
    m_arrayType = std::make_optional<std::shared_ptr<types::VariableType> >(type);
}

std::optional<ast::ASTNode *> ast::ArrayAccess::getNodeByToken(const Token &token) const {
    if (const auto result = m_accessExpression->getNodeByToken(token)) {
        return result;
    }

    if (const auto result = m_indexExpression->getNodeByToken(token)) {
        return result;
    }
    const auto ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<ArrayAccess *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::ArrayAccess::clone() {
    auto cloneNode = std::make_shared<ArrayAccess>(expressionToken(),
                                                   m_accessExpression->clone(),
                                                   m_indexExpression->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    if (m_arrayType)
        cloneNode->setArrayType(m_arrayType.value());
    return std::move(cloneNode);
}

void ast::ArrayAccess::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                      const std::shared_ptr<types::VariableType> &sourceParam,
                                      const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_accessExpression->makeNonGeneric(scope, sourceParam, genericParam);
    m_indexExpression->makeNonGeneric(scope, sourceParam, genericParam);
    m_arrayType = getOrMakeNonGenericType(m_arrayType.value(), genericParam, scope);
}

printer::PrintNode ast::ArrayAccess::printNode(printer::PrintNode &parentNode) {
    auto node = parentNode.print("ArrayAccess", expressionToken().lexical(), expressionToken().source_location,
                                 expressionType());
    auto indexNode = node.print("IndexNode", index()->expressionToken().lexical(),
                                index()->expressionToken().source_location);
    index()->printNode(indexNode);
    return node;
}
