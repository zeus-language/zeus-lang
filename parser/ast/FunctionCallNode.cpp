//
// Created by stefan on 29.08.25.
//

#include "ast/FunctionCallNode.h"

namespace ast {
    FunctionCallNode::FunctionCallNode(Token functionName, std::vector<Token> namespacePrefix,
                                       std::vector<std::shared_ptr<ASTNode> > args,
                                       const std::optional<std::shared_ptr<ast::RawType> > &genericParam)
        : ASTNode(std::move(functionName)), m_namespacePrefix(std::move(namespacePrefix)), m_args(std::move(args)),
          m_genericParam(genericParam) {
    }

    std::string FunctionCallNode::functionSignature() const {
        std::string signature;
        for (auto &ns: m_namespacePrefix) {
            signature += ns.lexical() + "::";
        }

        signature += functionName() + "(";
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

    void FunctionCallNode::setFunctionDefinition(FunctionDefinitionBase *func_def) {
        m_functionDefinition = func_def;
    }

    std::optional<FunctionDefinitionBase *> FunctionCallNode::functionDefinition() const {
        return (m_functionDefinition != nullptr) ? std::make_optional(m_functionDefinition) : std::nullopt;
    }

    std::optional<ASTNode *> FunctionCallNode::getNodeByToken(const Token &token) const {
        for (auto &arg: m_args) {
            if (auto result = arg->getNodeByToken(token); result.has_value()) {
                return result;
            }
        }
        const auto ownToken = expressionToken();
        return ownToken == token ? std::make_optional(const_cast<FunctionCallNode *>(this)) : std::nullopt;
    }

    std::shared_ptr<ASTNode> FunctionCallNode::clone() {
        std::vector<std::shared_ptr<ASTNode> > argClones;
        argClones.reserve(m_args.size());
        for (const auto &arg: m_args) {
            argClones.push_back(arg->clone());
        }
        auto prefixes = std::vector<Token>{};
        for (auto &token: m_namespacePrefix) {
            prefixes.emplace_back(token);
        }
        auto genericParam = (m_genericParam)
                                ? std::make_optional(m_genericParam.value())
                                : std::nullopt;
        auto cloneNode = std::make_shared<FunctionCallNode>(expressionToken(),
                                                            prefixes,
                                                            std::move(argClones),
                                                            genericParam);
        if (expressionType())
            cloneNode->setExpressionType(expressionType().value());
        if (genericType()) {
            cloneNode->setGenericType(genericType().value());
        }
        return std::move(cloneNode);
    }

    void FunctionCallNode::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                          const std::shared_ptr<types::VariableType> &sourceParam,
                                          const std::shared_ptr<types::VariableType> &genericParam) {
        ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
        if (genericType() && genericType() == sourceParam) {
            m_genericType = std::make_optional<std::shared_ptr<types::VariableType> >(genericParam);
        }

        for (const auto &arg: m_args) {
            arg->makeNonGeneric(scope, sourceParam, genericParam);
        }
    }

    printer::PrintNode FunctionCallNode::printNode(printer::PrintNode &parentNode) {
        const auto callNode = parentNode.print("FnCall", expressionToken().lexical(), expressionToken().source_location,
                                               expressionType());
        for (const auto &arg: m_args) {
            auto argNode = callNode.print("FnArg", arg->expressionToken().lexical(),
                                          arg->expressionToken().source_location);
            arg->printNode(argNode);
        }
        return callNode;
    }
} // ast
