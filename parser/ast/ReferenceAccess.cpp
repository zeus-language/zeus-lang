#include "ast/ReferenceAccess.h"

ast::ReferenceAccess::ReferenceAccess(Token name, std::shared_ptr<ASTNode> accessNode) : ASTNode(std::move(name),
        NodeType::REFERENCE_ACCESS),
    m_accessNode(std::move(accessNode)) {
}

const Token &ast::ReferenceAccess::fieldName() const {
    return expressionToken();
}

ast::ASTNode *ast::ReferenceAccess::accessNode() const {
    return m_accessNode.get();
}

bool ast::ReferenceAccess::constant() const {
    return m_accessNode->constant();
}

ast::ReferenceAccess::~ReferenceAccess() = default;

ast::ReferenceAccess::ReferenceAccess(ReferenceAccess &&) noexcept = default;

std::optional<ast::ASTNode *> ast::ReferenceAccess::getNodeByToken(const Token &token) const {
    if (const auto result = m_accessNode->getNodeByToken(token); result.has_value()) {
        return result;
    }
    const auto ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<ReferenceAccess *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::ReferenceAccess::clone() {
    auto cloneNode = std::make_shared<ReferenceAccess>(expressionToken(),
                                                       m_accessNode->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

void ast::ReferenceAccess::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
    ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
    m_accessNode->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::ReferenceAccess::printNode(printer::PrintNode &parentNode) {
    auto refNode = parentNode.print("ReferneceAccess", expressionToken().lexical(), expressionToken().source_location,
                                    expressionType());
    m_accessNode->printNode(refNode);
    return refNode;
}
