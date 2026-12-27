#include "ast/FieldAssignment.h"

ast::FieldAssignment::FieldAssignment(Token name, std::shared_ptr<ASTNode> accessNode,
                                      std::shared_ptr<ASTNode> expression) : ASTNode(std::move(name)),
                                                                             m_accessNode(std::move(accessNode)),
                                                                             m_expression(std::move(expression)) {
}

ast::ASTNode *ast::FieldAssignment::expression() const {
    return m_expression.get();
}

ast::ASTNode *ast::FieldAssignment::accessNode() const {
    return m_accessNode.get();
}

ast::FieldAssignment::~FieldAssignment() = default;

ast::FieldAssignment::FieldAssignment(FieldAssignment &&) noexcept = default;

std::optional<std::shared_ptr<types::VariableType> > ast::FieldAssignment::structType() const {
    return m_structType;
}

void ast::FieldAssignment::setStructType(std::shared_ptr<types::VariableType> type) {
    m_structType = std::make_optional<std::shared_ptr<types::VariableType> >(type);
}

std::optional<ast::ASTNode *> ast::FieldAssignment::getNodeByToken(const Token &token) const {
    auto result = m_accessNode->getNodeByToken(token);
    if (result) {
        return result;
    }
    result = m_expression->getNodeByToken(token);
    if (result) {
        return result;
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::FieldAssignment::clone() {
    auto cloneNode = std::make_shared<FieldAssignment>(expressionToken(),
                                                       m_accessNode->clone(),
                                                       m_expression->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    if (m_structType)
        cloneNode->setStructType(m_structType.value());
    return std::move(cloneNode);
}

void ast::FieldAssignment::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_accessNode->makeNonGeneric(scope, sourceParam, genericParam);
    m_expression->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::FieldAssignment::printNode(printer::PrintNode &parentNode) {
    auto accessNode = parentNode.print("FieldAssignment", expressionToken().lexical(),
                                       expressionToken().source_location,
                                       expressionType());
    m_accessNode->printNode(accessNode);
    m_expression->printNode(accessNode);
    return accessNode;
}
