#include "ast/Comparison.h"

ast::Comparison::Comparison(Token name, CMPOperator op, std::shared_ptr<ASTNode> lhs,
                            std::shared_ptr<ASTNode> rhs) : OperatorNode(std::move(name), ast::NodeType::OTHER,
                                                                         std::move(lhs), std::move(rhs)
                                                            ), m_operator(op) {
}

ast::Comparison::~Comparison() = default;

ast::CMPOperator ast::Comparison::cmpoperator() const { return m_operator; }

std::string ast::Comparison::operatorFunctionName() const {
    switch (m_operator) {
        case CMPOperator::GREATER:
            return "__gt__";
        case CMPOperator::LESS:
            return "__lt__";
        case CMPOperator::GREATER_EQUAL:
            return "__ge__";
        case CMPOperator::LESS_EQUAL:
            return "__le__";
        case CMPOperator::EQUALS:
            return "__eq__";
        case CMPOperator::NOT_EQUALS:
            return "__ne__";
    }
    return "";
}

std::optional<ast::ASTNode *> ast::Comparison::getNodeByToken(const Token &token) const {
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

std::shared_ptr<ast::ASTNode> ast::Comparison::clone() {
    auto cloneNode = std::make_shared<Comparison>(expressionToken(),
                                                  m_operator,
                                                  m_lhs->clone(),
                                                  m_rhs->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::Comparison::printNode(printer::PrintNode &parentNode) {
    auto cmpNode = parentNode.print("Compare", expressionToken().lexical(), expressionToken().source_location,
                                    expressionType());
    m_lhs->printNode(cmpNode);
    m_rhs->printNode(cmpNode);
    return cmpNode;
}
