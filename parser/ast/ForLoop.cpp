#include "ast/ForLoop.h"

ast::ForLoop::ForLoop(Token forToken, Token iterator, std::shared_ptr<ASTNode> rangeStart, const bool isConstant,
                      std::shared_ptr<BlockNode> body) : ASTNode(std::move(forToken),
                                                                 ast::NodeType::FOR_LOOP),
                                                         m_iterator(std::move(iterator)),
                                                         m_range(std::move(rangeStart)),
                                                         m_isConstant(isConstant),
                                                         m_block(std::move(body)) {
}

ast::ForLoop::~ForLoop() = default;

ast::ForLoop::ForLoop(ForLoop &&) = default;

Token ast::ForLoop::iteratorToken() const { return m_iterator; }

ast::ASTNode *ast::ForLoop::range() const { return m_range.get(); }

bool ast::ForLoop::isConstant() const { return m_isConstant; }

ast::BlockNode *ast::ForLoop::block() const { return m_block.get(); }

std::optional<ast::ASTNode *> ast::ForLoop::getNodeByToken(const Token &token) const {
    auto result = m_range->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    return m_block->getNodeByToken(token);
}

std::shared_ptr<ast::ASTNode> ast::ForLoop::clone() {
    auto blockClones = m_block->cloneBlock();
    auto cloneNode = std::make_shared<ForLoop>(expressionToken(),
                                               m_iterator,
                                               m_range->clone(),
                                               m_isConstant,
                                               std::move(blockClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::ForLoop::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                  const std::shared_ptr<types::VariableType> &sourceParam,
                                  const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_range->makeNonGeneric(scope, sourceParam, genericParam);
    for (const auto &stmt: m_block->statements()) {
        stmt->makeNonGeneric(scope, sourceParam, genericParam);
    }
}

printer::PrintNode ast::ForLoop::printNode(printer::PrintNode &parentNode) {
    auto forNode = parentNode.print("ForNode", expressionToken().lexical(), expressionToken().source_location,
                                    expressionType());
    auto iterator = forNode.print("iterator", m_iterator.lexical(), m_iterator.source_location);
    m_range->printNode(iterator);
    m_block->printNode(forNode);
    return forNode;
}
