#include "ast/FieldAccess.h"

ast::FieldAccess::FieldAccess(Token name, std::shared_ptr<ASTNode> accessNode) : ASTNode(std::move(name)),
    m_accessNode(std::move(accessNode)) {
}

const Token &ast::FieldAccess::fieldName() const {
    return expressionToken();
}

ast::ASTNode *ast::FieldAccess::accessNode() const {
    return m_accessNode.get();
}

ast::FieldAccess::~FieldAccess() = default;

ast::FieldAccess::FieldAccess(FieldAccess &&) noexcept = default;

const std::optional<std::shared_ptr<types::VariableType> > &ast::FieldAccess::structType() const {
    return m_structType;
}

void ast::FieldAccess::setStructType(std::shared_ptr<types::VariableType> type) {
    m_structType = std::make_optional<std::shared_ptr<types::VariableType> >(type);
}

bool ast::FieldAccess::constant() const {
    return m_accessNode->constant();
}

std::optional<ast::ASTNode *> ast::FieldAccess::getNodeByToken(const Token &token) const {
    auto result = m_accessNode->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    auto ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<FieldAccess *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::FieldAccess::clone() {
    auto cloneNode = std::make_shared<FieldAccess>(expressionToken(), std::move(m_accessNode->clone()));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    if (m_structType)
        cloneNode->setStructType(m_structType.value());
    return std::move(cloneNode);
}

void ast::FieldAccess::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                      const std::shared_ptr<types::VariableType> &sourceParam,
                                      const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_accessNode->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::FieldAccess::printNode(printer::PrintNode &parentNode) {
    auto accessNode = parentNode.print("FieldAccess", expressionToken().lexical(), expressionToken().source_location,
                                       expressionType());
    m_accessNode->printNode(accessNode);
    return accessNode;
}
