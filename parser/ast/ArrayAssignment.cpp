#include "ast/ArrayAssignment.h"

ast::ArrayAssignment::ArrayAssignment(Token name, std::shared_ptr<ASTNode> accessNode,
                                      std::shared_ptr<ASTNode> expression,
                                      std::shared_ptr<ASTNode> index) : ASTNode(std::move(name)),
                                                                        m_accessNode(std::move(accessNode)),
                                                                        m_value(std::move(expression)),
                                                                        m_index(std::move(index)) {
}

ast::ASTNode *ast::ArrayAssignment::index() const {
    return m_index.get();
}

ast::ASTNode *ast::ArrayAssignment::value() const {
    return m_value.get();
}

ast::ASTNode *ast::ArrayAssignment::accessNode() const {
    return m_accessNode.get();
}

ast::ArrayAssignment::~ArrayAssignment() = default;

Token ast::ArrayAssignment::arrayToken() const {
    return expressionToken();
}

void ast::ArrayAssignment::setArrayType(const std::shared_ptr<types::VariableType> &arrayType) {
    m_arrayType = arrayType;
}

std::shared_ptr<types::VariableType> ast::ArrayAssignment::arrayType() const {
    return m_arrayType;
}

ast::ArrayAssignment::ArrayAssignment(ArrayAssignment &&) noexcept = default;

std::optional<ast::ASTNode *> ast::ArrayAssignment::getNodeByToken(const Token &token) const {
    auto result = m_accessNode->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    result = m_value->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    result = m_index->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    const auto ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<ArrayAssignment *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::ArrayAssignment::clone() {
    auto cloneNode = std::make_shared<ArrayAssignment>(expressionToken(),
                                                       m_accessNode->clone(),
                                                       m_value->clone(),
                                                       m_index->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    if (m_arrayType)
        cloneNode->setArrayType(m_arrayType);
    return std::move(cloneNode);
}

void ast::ArrayAssignment::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_accessNode->makeNonGeneric(scope, sourceParam, genericParam);
    m_value->makeNonGeneric(scope, sourceParam, genericParam);
    m_index->makeNonGeneric(scope, sourceParam, genericParam);
    m_arrayType = getOrMakeNonGenericType(m_arrayType, genericParam, scope);
}

printer::PrintNode ast::ArrayAssignment::printNode(printer::PrintNode &parentNode) {
    auto node = parentNode.print("ArrayAssignment", expressionToken().lexical(), expressionToken().source_location,
                                 expressionType());
    auto indexNode = node.print("IndexNode", index()->expressionToken().lexical(),
                                index()->expressionToken().source_location);
    index()->printNode(indexNode);
    m_value->printNode(node);
    return node;
}
