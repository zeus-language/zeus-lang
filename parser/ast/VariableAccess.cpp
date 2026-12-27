#include "ast/VariableAccess.h"

#include <iostream>
#include <ostream>

static int numberOfVariableAccesses = 0;


ast::VariableAccess::VariableAccess(Token name) : ASTNode(std::move(name), NodeType::VARIABLE_ACCESS) {
    numberOfVariableAccesses++;
}

ast::VariableAccess::~VariableAccess() {
    numberOfVariableAccesses--;
    //    std::cerr << "VariableAccess destroyed, remaining: " << numberOfVariableAccesses << std::endl;
}

ast::VariableAccess::VariableAccess(VariableAccess &&) = default;

void ast::VariableAccess::setConstant(const bool constant) {
    m_constant = constant;
}

bool ast::VariableAccess::constant() const {
    return m_constant;
}

std::shared_ptr<ast::ASTNode> ast::VariableAccess::clone() {
    auto name = expressionToken();
    auto cloneNode = std::make_shared<VariableAccess>(name);
    cloneNode->setConstant(m_constant);
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::VariableAccess::printNode(printer::PrintNode &parentNode) {
    return parentNode.print("VariableAccess", expressionToken().lexical(), expressionToken().source_location,
                            expressionType());
}
