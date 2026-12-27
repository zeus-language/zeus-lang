#include "ast/MethodCallNode.h"

ast::MethodCallNode::MethodCallNode(Token functionName, std::shared_ptr<ASTNode> instanceNode,
                                    std::vector<std::shared_ptr<ASTNode> > args) : ASTNode(std::move(functionName),
        ast::NodeType::METHOD_CALL),
    m_instanceNode(std::move(instanceNode)),
    m_args(std::move(args)) {
}

ast::MethodCallNode::~MethodCallNode() = default;

std::string ast::MethodCallNode::functionName() const { return expressionToken().lexical(); }

std::vector<std::shared_ptr<ast::ASTNode> > &ast::MethodCallNode::args() { return m_args; }

std::string ast::MethodCallNode::functionSignature() const {
    std::string signature;
    signature += functionName() + "(";
    signature += m_instanceNode->expressionType().has_value()
                     ? m_instanceNode->expressionType().value()->name()
                     : "unknown";
    if (!m_args.empty()) {
        signature += ", ";
    }
    for (size_t i = 0; i < m_args.size(); ++i) {
        if (m_args[i]->expressionType().has_value()) {
            signature += m_args[i]->expressionType().value()->name();
        } else {
            signature += "unknown";
        }
        if (i < m_args.size() - 1) {
            signature += ", ";
        }
    }
    signature += ")";
    return signature;
}

ast::MethodCallNode::MethodCallNode(MethodCallNode &&) noexcept = default;

ast::ASTNode *ast::MethodCallNode::instanceNode() const {
    return m_instanceNode.get();
}

std::optional<ast::ASTNode *> ast::MethodCallNode::getNodeByToken(const Token &token) const {
    for (auto &arg: m_args) {
        if (auto result = arg->getNodeByToken(token); result.has_value()) {
            return result;
        }
    }
    if (const auto result = instanceNode()->getNodeByToken(token); result.has_value()) {
        return result;
    }
    const auto &ownToken = expressionToken();
    return ownToken == token ? std::make_optional(const_cast<MethodCallNode *>(this)) : std::nullopt;
}

std::shared_ptr<ast::ASTNode> ast::MethodCallNode::clone() {
    std::vector<std::shared_ptr<ASTNode> > argsClones;
    argsClones.reserve(m_args.size());
    for (const auto &arg: m_args) {
        argsClones.push_back(arg->clone());
    }
    auto cloneNode = std::make_shared<MethodCallNode>(expressionToken(),
                                                      m_instanceNode->clone(),
                                                      std::move(argsClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    return std::move(cloneNode);
}

printer::PrintNode ast::MethodCallNode::printNode(printer::PrintNode &parentNode) {
    auto callNode = parentNode.print("MethodCall", expressionToken().lexical(), expressionToken().source_location,
                                     expressionType());
    auto instanceNode = callNode.print("instance", m_instanceNode->expressionToken().lexical(),
                                       m_instanceNode->expressionToken().source_location);
    m_instanceNode->printNode(instanceNode);

    for (const auto &arg: m_args) {
        auto argNode = callNode.print("FnArg", arg->expressionToken().lexical(),
                                      arg->expressionToken().source_location);
        arg->printNode(argNode);
    }
    return callNode;
}
