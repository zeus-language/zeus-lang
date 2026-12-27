#include "ast/BinaryExpression.h"

ast::BinaryExpression::BinaryExpression(Token name, BinaryOperator op, std::shared_ptr<ASTNode> rhs) : OperatorNode(
        std::move(name),
        NodeType::BINARY_EXPRESSION,
        nullptr, std::move(rhs)),
    m_operator(op) {
}

ast::BinaryExpression::BinaryExpression(Token name, BinaryOperator op, std::shared_ptr<ASTNode> lhs,
                                        std::shared_ptr<ASTNode> rhs) : OperatorNode(std::move(name),
                                                                            NodeType::BINARY_EXPRESSION,
                                                                            std::move(lhs), std::move(rhs)),
                                                                        m_operator(op) {
}

ast::BinaryExpression::~BinaryExpression() = default;

ast::BinaryOperator ast::BinaryExpression::binoperator() const { return m_operator; }

std::string ast::BinaryExpression::operatorFunctionName() const {
    switch (m_operator) {
        case BinaryOperator::ADD:
            return "__add__";
        case BinaryOperator::SUB:
            return "__sub__";
        case BinaryOperator::MUL:
            return "__mul__";
        case BinaryOperator::DIV:
            return "__div__";
        case BinaryOperator::MOD:
            return "__mod__";
        case BinaryOperator::POW:
            return "__pow__";
        case BinaryOperator::AND:
            break;
        case BinaryOperator::OR:
            break;
        case BinaryOperator::LEFT_SHIFT:
            break;
        case BinaryOperator::RIGHT_SHIFT:
            break;
        case BinaryOperator::NOT:
            break;
        case BinaryOperator::UNARY_MINUS:
            break;
    }
    return "";
}

bool ast::BinaryExpression::constant() const {
    return m_lhs->constant() && m_rhs->constant();
}

std::optional<ast::ASTNode *> ast::BinaryExpression::getNodeByToken(const Token &token) const {
    if (m_lhs) {
        if (const auto result = m_lhs->getNodeByToken(token)) {
            return result;
        }
    }
    if (const auto result = m_rhs->getNodeByToken(token)) {
        return result;
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::BinaryExpression::clone() {
    auto cloneNode = std::make_shared<BinaryExpression>(expressionToken(),
                                                        m_operator,
                                                        m_lhs->clone(),
                                                        m_rhs->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::BinaryExpression::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                           const std::shared_ptr<types::VariableType> &sourceParam,
                                           const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    if (m_lhs)
        m_lhs->makeNonGeneric(scope, sourceParam, genericParam);
    m_rhs->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::BinaryExpression::printNode(printer::PrintNode &parentNode) {
    auto binExprNode = parentNode.print("BinaryExpression", expressionToken().lexical(),
                                        expressionToken().source_location, expressionType());
    if (m_lhs)
        m_lhs->printNode(binExprNode);
    m_rhs->printNode(binExprNode);
    return binExprNode;
}
