#include "ast/WhileLoop.h"

ast::ASTNode *ast::WhileLoop::condition() const { return m_condition.get(); }

ast::WhileLoop::~WhileLoop() = default;

ast::WhileLoop::WhileLoop(WhileLoop &&) noexcept = default;

std::optional<ast::ASTNode *> ast::WhileLoop::getNodeByToken(const Token &token) const {
    auto result = m_condition->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    return m_block->getNodeByToken(token);
}

std::shared_ptr<ast::ASTNode> ast::WhileLoop::clone() {
    auto blockClones = m_block->cloneBlock();
    auto cloneNode = std::make_shared<WhileLoop>(expressionToken(),
                                                 m_condition->clone(),
                                                 std::move(blockClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::WhileLoop::printNode(printer::PrintNode &parentNode) {
    auto whileNode = parentNode.print("WhileNode", expressionToken().lexical(), expressionToken().source_location,
                                      expressionType());
    m_condition->printNode(parentNode);
    m_block->printNode(parentNode);
    return whileNode;
}
