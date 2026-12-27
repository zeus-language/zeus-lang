#include "ast/BinaryAssignmentExpression.h"

ast::BinaryAssignmentExpression::BinaryAssignmentExpression(Token name, BinaryAssignmentOperator op,
                                                            std::shared_ptr<ASTNode> lhs,
                                                            std::shared_ptr<ASTNode> rhs) : OperatorNode(
        std::move(name),
        NodeType::BINARY_ASSIGN_EXPRESSION,
        std::move(lhs), std::move(rhs)),
    m_operator(op) {
}

ast::BinaryAssignmentExpression::~BinaryAssignmentExpression() = default;

ast::BinaryAssignmentOperator ast::BinaryAssignmentExpression::binoperator() const { return m_operator; }

std::string ast::BinaryAssignmentExpression::operatorFunctionName() const {
    switch (m_operator) {
        case BinaryAssignmentOperator::ADD:
            return "__add_assign__";
        case BinaryAssignmentOperator::SUB:
            return "__sub_assign__";
        case BinaryAssignmentOperator::MUL:
            return "__mul_assign__";
        case BinaryAssignmentOperator::DIV:
            return "__div_assign__";
        case BinaryAssignmentOperator::MOD:
            return "__mod_assign__";
        case BinaryAssignmentOperator::POW:
            return "__pow_assign__";
        case BinaryAssignmentOperator::AND:
            return "__and_assign__";
        case BinaryAssignmentOperator::OR:
            return "__or_assign__";
        case BinaryAssignmentOperator::LEFT_SHIFT:
            return "__lshift_assign__";
        case BinaryAssignmentOperator::RIGHT_SHIFT:
            return "__rshift_assign__";
        case BinaryAssignmentOperator::NOT:
            break;
        case BinaryAssignmentOperator::UNARY_MINUS:
            break;
        case BinaryAssignmentOperator::XOR:
            break;
    }
    return "";
}

bool ast::BinaryAssignmentExpression::constant() const {
    return m_lhs->constant() && m_rhs->constant();
}

std::optional<ast::ASTNode *> ast::BinaryAssignmentExpression::getNodeByToken(const Token &token) const {
    auto result = m_lhs->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    result = m_rhs->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    return std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::BinaryAssignmentExpression::clone() {
    auto cloneNode = std::make_shared<BinaryAssignmentExpression>(expressionToken(),
                                                                  m_operator,
                                                                  m_lhs->clone(),
                                                                  m_rhs->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::BinaryAssignmentExpression::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                                     const std::shared_ptr<types::VariableType> &sourceParam,
                                                     const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_lhs->makeNonGeneric(scope, sourceParam, genericParam);
    m_rhs->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::BinaryAssignmentExpression::printNode(printer::PrintNode &parentNode) {
    auto assignNode = parentNode.print("BinaryAssignment", expressionToken().lexical(),
                                       expressionToken().source_location, expressionType());

    m_lhs->printNode(assignNode);
    m_rhs->printNode(assignNode);
    return assignNode;
}
