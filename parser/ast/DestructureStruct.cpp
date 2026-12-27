#include "ast/DestructureStruct.h"

ast::DestructureStruct::DestructureStruct(const Token &token, const Token &variantName,
                                          const std::vector<Token> &
                                          memberNames) : ASTNode(token, NodeType::DESTRUCTURE_STRUCT),
                                                         m_variantName(variantName), m_memberNames(memberNames) {
}

ast::DestructureStruct::~DestructureStruct() = default;

ast::DestructureStruct::DestructureStruct(DestructureStruct &&) noexcept = default;

Token ast::DestructureStruct::variantName() const {
    return m_variantName;
}

void ast::DestructureStruct::setAccessNode(ast::ASTNode *accessNode) {
    m_accessNode = accessNode;
}

ast::ASTNode *ast::DestructureStruct::accessNode() const {
    return m_accessNode;
}

const std::vector<Token> &ast::DestructureStruct::memberNames() const {
    return m_memberNames;
}

std::shared_ptr<ast::ASTNode> ast::DestructureStruct::clone() {
    auto members = std::vector(m_memberNames);
    auto cloneNode = std::make_shared<DestructureStruct>(expressionToken(), m_variantName, members);
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    cloneNode->setAccessNode(m_accessNode);
    return std::move(cloneNode);
}

printer::PrintNode ast::DestructureStruct::printNode(printer::PrintNode &parentNode) {
    auto node = parentNode.print("DestructureStruct",
                                 expressionToken().lexical() + "::" + m_variantName.lexical(),
                                 expressionToken().source_location,
                                 expressionType());
    for (auto &member: m_memberNames) {
        std::ignore = node.print("MemberName", member.lexical(), member.source_location);
    }
    return node;
}
