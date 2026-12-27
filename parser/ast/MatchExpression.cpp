#include "ast/MatchExpression.h"

ast::MatchExpression::MatchExpression(Token name, std::shared_ptr<ASTNode> accessNode,
                                      std::vector<MatchCase> matchCases) : ASTNode(std::move(name),
                                                                               ast::NodeType::MATCH_EXPRESSION),
                                                                           m_accessNode(std::move(accessNode)),
                                                                           m_matchCases(std::move(matchCases)) {
}

ast::ASTNode *ast::MatchExpression::accessNode() const {
    return m_accessNode.get();
}

ast::MatchExpression::~MatchExpression() = default;

ast::MatchExpression::MatchExpression(MatchExpression &&) noexcept = default;

bool ast::MatchExpression::constant() const {
    return m_accessNode->constant();
}

std::vector<ast::MatchCase> &ast::MatchExpression::matchCases() {
    return m_matchCases;
}

std::optional<ast::ASTNode *> ast::MatchExpression::getNodeByToken(const Token &token) const {
    auto result = m_accessNode->getNodeByToken(token);
    if (result.has_value()) {
        return result;
    }
    for (auto &[keys,expression]: m_matchCases) {
        for (auto &key: keys) {
            result = key->getNodeByToken(token);
            if (result) {
                return result;
            }
        }
        result = expression->getNodeByToken(token);
        if (result) {
            return result;
        }
    }
    auto ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<MatchExpression *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::MatchExpression::clone() {
    std::vector<MatchCase> matchCaseClones;
    for (auto &[matchKeys, expression]: m_matchCases) {
        std::vector<std::shared_ptr<ASTNode> > keyClones;
        for (const auto &key: matchKeys) {
            auto clonedKey = key->clone();
            keyClones.push_back(clonedKey);
        }
        matchCaseClones.push_back(MatchCase{std::move(keyClones), expression->clone()});
    }
    auto cloneNode = std::make_shared<MatchExpression>(expressionToken(),
                                                       m_accessNode->clone(),
                                                       std::move(matchCaseClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());

    for (auto &[matchKeys,_]: cloneNode->matchCases()) {
        for (auto &key: matchKeys) {
            if (auto destruct = std::dynamic_pointer_cast<DestructureTuple>(key)) {
                destruct->setAccessNode(cloneNode->accessNode());
            } else if (auto destruct2 = std::dynamic_pointer_cast<DestructureStruct>(key)) {
                destruct2->setAccessNode(cloneNode->accessNode());
            }
        }
    }

    return std::move(cloneNode);
}

bool ast::MatchExpression::hasReturnStatement() const {
    for (auto &[matchKeys, expression]: m_matchCases) {
        if (expression->hasReturnStatement())
            return true;
    }
    return false;
}

void ast::MatchExpression::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
    for (auto &[matchKeys, expression]: m_matchCases) {
        for (const auto &key: matchKeys) {
            key->makeNonGeneric(scope, sourceParam, genericParam);
        }
        expression->makeNonGeneric(scope, sourceParam, genericParam);
    }
    m_accessNode->makeNonGeneric(scope, sourceParam, genericParam);
}

printer::PrintNode ast::MatchExpression::printNode(printer::PrintNode &parentNode) {
    auto matchNode = parentNode.print("MatchExpression", expressionToken().lexical(), expressionToken().source_location,
                                      expressionType());
    m_accessNode->printNode(matchNode);
    for (auto &[matchKeys, expression]: m_matchCases) {
        std::optional<printer::PrintNode> lastKey = std::nullopt;
        for (auto &key: matchKeys) {
            lastKey = key->printNode(matchNode);
        }
        expression->printNode(lastKey.value());
    }
    return matchNode;
}
