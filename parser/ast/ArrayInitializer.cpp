#include "ast/ArrayInitializer.h"

ast::ArrayInitializer::ArrayInitializer(Token token,
                                        std::vector<std::shared_ptr<ast::ASTNode> >
                                        elements) : ASTNode(std::move(token)), m_elements(std::move(elements)) {
}

ast::ArrayInitializer::~ArrayInitializer() = default;

ast::ArrayInitializer::ArrayInitializer(ArrayInitializer &&) noexcept = default;

const std::vector<std::shared_ptr<ast::ASTNode> > &ast::ArrayInitializer::elements() const { return m_elements; }

bool ast::ArrayInitializer::constant() const {
    for (const auto &element: m_elements) {
        if (!element->constant()) {
            return false;
        }
    }
    return true;
}

std::shared_ptr<ast::ASTNode> ast::ArrayInitializer::clone() {
    std::vector<std::shared_ptr<ast::ASTNode> > elementClones;
    for (const auto &element: m_elements) {
        elementClones.push_back(element->clone());
    }
    auto cloneNode = std::make_shared<ArrayInitializer>(expressionToken(),
                                                        std::move(elementClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::ArrayInitializer::printNode(printer::PrintNode &parentNode) {
    auto baseNode = parentNode.print("ArrayInitializer", "-", expressionToken().source_location, expressionType());
    for (const auto &element: m_elements) {
        element->printNode(baseNode);
    }
    return baseNode;
}
