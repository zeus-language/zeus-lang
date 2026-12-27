#include "ast/TypeCast.h"
#include "ast/VariableDeclaration.h"

ast::TypeCast::TypeCast(const Token &token, std::shared_ptr<RawType> type,
                        std::shared_ptr<ASTNode> value) : ASTNode(token, NodeType::TYPE_CAST),
                                                          m_value(std::move(value)), m_type(std::move(type)) {
}

ast::TypeCast::~TypeCast() = default;

ast::TypeCast::TypeCast(TypeCast &&) noexcept = default;

ast::ASTNode *ast::TypeCast::value() const { return m_value.get(); }

ast::RawType *ast::TypeCast::rawType() const {
    return m_type.get();
}

std::optional<ast::ASTNode *> ast::TypeCast::getNodeByToken(const Token &token) const {
    return m_value->getNodeByToken(token);
}

bool ast::TypeCast::constant() const {
    return m_value->constant();
}

std::shared_ptr<ast::ASTNode> ast::TypeCast::clone() {
    auto cloneNode = std::make_shared<TypeCast>(expressionToken(),
                                                m_type->clone(),
                                                m_value->clone());
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::TypeCast::printNode(printer::PrintNode &parentNode) {
    auto castNode = parentNode.print("TypeCast", expressionToken().lexical(), expressionToken().source_location,
                                     expressionType());
    m_value->printNode(castNode);
    return castNode;
}
