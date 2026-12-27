#include "ast/DeferStatement.h"

ast::DeferStatement::DeferStatement(Token token, std::shared_ptr<ASTNode> deferredNode) : ASTNode(std::move(token)),
    m_deferredNode(std::move(deferredNode)) {
}

ast::DeferStatement::~DeferStatement() = default;

ast::ASTNode *ast::DeferStatement::deferredNode() const { return m_deferredNode.get(); }

std::shared_ptr<ast::ASTNode> ast::DeferStatement::clone() {
    auto cloneNode = std::make_shared<DeferStatement>(expressionToken(), m_deferredNode->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

std::optional<ast::ASTNode *> ast::DeferStatement::getNodeByToken(const Token &token) const {
    if (expressionToken() == token) {
        return const_cast<DeferStatement *>(this);
    }
    if (m_deferredNode) {
        if (const auto result = m_deferredNode->getNodeByToken(token)) {
            return result;
        }
    }
    return std::nullopt;
}

printer::PrintNode ast::DeferStatement::printNode(printer::PrintNode &parentNode) {
    auto deferNode = parentNode.print("DeferStatement", expressionToken().lexical(), expressionToken().source_location);
    m_deferredNode->printNode(deferNode);
    return deferNode;
}
