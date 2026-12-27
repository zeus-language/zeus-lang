#include "ast/ArrayRepeatInitializer.h"

ast::ArrayRepeatInitializer::ArrayRepeatInitializer(Token token, std::shared_ptr<ast::ASTNode> value,
                                                    std::shared_ptr<ast::ASTNode> count) : ASTNode(std::move(token)),
    m_value(std::move(value)), m_count(std::move(count)) {
}

ast::ArrayRepeatInitializer::~ArrayRepeatInitializer() = default;

ast::ArrayRepeatInitializer::ArrayRepeatInitializer(ArrayRepeatInitializer &&) = default;

ast::ASTNode *ast::ArrayRepeatInitializer::value() const {
    return m_value.get();
}

ast::ASTNode *ast::ArrayRepeatInitializer::count() const {
    return m_count.get();
}

bool ast::ArrayRepeatInitializer::constant() const {
    return true;
}

std::shared_ptr<ast::ASTNode> ast::ArrayRepeatInitializer::clone() {
    auto values = m_value->clone();
    auto counts = m_count->clone();
    auto cloneNode = std::make_shared<ArrayRepeatInitializer>(expressionToken(),
                                                              std::move(values), std::move(counts));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}
