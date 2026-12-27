#include "ast/RangeExpression.h"

ast::RangeExpression::RangeExpression(Token name, std::shared_ptr<ASTNode> start, std::shared_ptr<ASTNode> end,
                                      const bool is_inclusive) : ASTNode(std::move(name)),
                                                                 m_start(std::move(start)),
                                                                 m_end(std::move(end)), m_is_inclusive(is_inclusive) {
}

ast::RangeExpression::~RangeExpression() = default;

ast::RangeExpression::RangeExpression(RangeExpression &&) = default;

ast::ASTNode *ast::RangeExpression::start() const {
    return m_start.get();
}

ast::ASTNode *ast::RangeExpression::end() const {
    return m_end.get();
}

bool ast::RangeExpression::constant() const {
    return m_start->constant() && m_end->constant();
}

bool ast::RangeExpression::isInclusive() const {
    return m_is_inclusive;
}

std::optional<ast::ASTNode *> ast::RangeExpression::getNodeByToken(const Token &token) const {
    auto result = m_start->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    result = m_end->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::RangeExpression::clone() {
    auto cloneNode = std::make_shared<RangeExpression>(expressionToken(),
                                                       m_start->clone(),
                                                       m_end->clone(),
                                                       m_is_inclusive);
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::RangeExpression::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_start->makeNonGeneric(scope, sourceParam, genericParam);
    m_end->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::RangeExpression::printNode(printer::PrintNode &parentNode) {
    auto rangeNode = parentNode.print("RangeExpression", expressionToken().lexical(), expressionToken().source_location,
                                      expressionType());
    m_start->printNode(rangeNode);
    m_end->printNode(rangeNode);
    return rangeNode;
}
