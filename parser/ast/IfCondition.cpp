#include "ast/IfCondition.h"


ast::IfCondition::IfCondition(Token token, std::shared_ptr<ASTNode> condition, std::shared_ptr<BlockNode> ifBlock,
                              std::optional<std::shared_ptr<BlockNode> > elseBlock) : ASTNode(std::move(token),
        NodeType::IF_STATEMENT),
    m_condition(std::move(condition)),
    m_ifBlock(std::move(ifBlock)),
    m_elseBlock(std::move(elseBlock)) {
}

std::optional<ast::ASTNode *> ast::IfCondition::getNodeByToken(const Token &token) const {
    auto result = m_condition->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    result = m_ifBlock->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    if (m_elseBlock) {
        result = m_elseBlock.value()->getNodeByToken(token);
        if (result.has_value()) {
            return result;
        }
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::IfCondition::clone() {
    auto ifBlock = m_ifBlock->cloneBlock();

    auto elseBlock = m_elseBlock.has_value()
                         ? std::make_optional<std::shared_ptr<BlockNode> >(m_elseBlock.value()->cloneBlock())
                         : std::nullopt;
    auto conditionClone = m_condition->clone();
    auto cloneNode = std::make_shared<IfCondition>(expressionToken(), std::move(conditionClone),
                                                   std::move(ifBlock), std::move(elseBlock));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::IfCondition::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                      const std::shared_ptr<types::VariableType> &sourceParam,
                                      const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_condition->makeNonGeneric(scope, sourceParam, genericParam);
    for (auto &stmt: m_ifBlock->statements()) {
        stmt->makeNonGeneric(scope, sourceParam, genericParam);
    }
    if (m_elseBlock) {
        for (const auto &stmt: m_elseBlock.value()->statements()) {
            stmt->makeNonGeneric(scope, sourceParam, genericParam);
        }
    }
}

bool ast::IfCondition::hasReturnStatement() const {
    if (m_elseBlock && m_elseBlock.value()->hasReturnStatement())
        return true;
    return m_ifBlock->hasReturnStatement();
}

printer::PrintNode ast::IfCondition::printNode(printer::PrintNode &parentNode) {
    auto ifNode = parentNode.print("IfExpression", expressionToken().lexical(), expressionToken().source_location);
    m_ifBlock->printNode(ifNode);

    if (m_elseBlock) {
        auto elseNode = parentNode.print("ElseExpression", expressionToken().lexical(),
                                         expressionToken().source_location);
        m_elseBlock.value()->printNode(elseNode);
    }
    return ifNode;
}
