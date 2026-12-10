//
// Created by stefan on 29.08.25.
//

#ifndef ZEUS_LANG_FUNCTIONCALLNODE_H
#define ZEUS_LANG_FUNCTIONCALLNODE_H
#include <memory>
#include <utility>
#include <vector>

#include "ASTNode.h"
#include "FunctionDefinitionBase.h"
#include "lexer/Lexer.h"

namespace ast {
    class FunctionCallNode : public ASTNode {
        std::vector<Token> m_namespacePrefix;
        std::vector<std::shared_ptr<ASTNode> > m_args;
        std::optional<std::shared_ptr<ast::RawType> > m_genericParam;
        std::optional<std::shared_ptr<types::VariableType> > m_genericType = std::nullopt;
        FunctionDefinitionBase *m_functionDefinition = nullptr;

    public:
        explicit FunctionCallNode(Token functionName, std::vector<Token> namespacePrefix,
                                  std::vector<std::shared_ptr<ASTNode> > args,
                                  const std::optional<std::shared_ptr<ast::RawType> > &genericParam);

        ~FunctionCallNode() override = default;

        [[nodiscard]] std::string functionName() const { return expressionToken().lexical(); }

        [[nodiscard]] std::string firstNamespace() const {
            return m_namespacePrefix.empty() ? "" : m_namespacePrefix[0].lexical();
        }

        [[nodiscard]] std::string modulePathName() const {
            std::string name;
            for (auto &ns: m_namespacePrefix) {
                name += ns.lexical() + "::";
            }
            return name;
        }

        std::vector<std::shared_ptr<ASTNode> > &args() { return m_args; }

        [[nodiscard]] std::string functionSignature() const;

        [[nodiscard]] std::optional<std::shared_ptr<ast::RawType> > genericParam() const {
            return m_genericParam;
        }

        void setGenericType(const std::shared_ptr<types::VariableType> &genericType) {
            m_genericType = std::make_optional<std::shared_ptr<types::VariableType> >(genericType);
        }

        [[nodiscard]] std::optional<std::shared_ptr<types::VariableType> > genericType() const {
            return m_genericType;
        }

        void setFunctionDefinition(FunctionDefinitionBase *func_def);

        [[nodiscard]] std::optional<FunctionDefinitionBase *> functionDefinition() const;


        FunctionCallNode(FunctionCallNode &&) = default;

        FunctionCallNode(const FunctionCallNode &) = delete;

        FunctionCallNode &operator=(FunctionCallNode &&) = delete;

        FunctionCallNode &operator=(const FunctionCallNode &) = delete;

        std::optional<ASTNode *> getNodeByToken(const Token &token) const override {
            for (auto &arg: m_args) {
                if (auto result = arg->getNodeByToken(token); result.has_value()) {
                    return result;
                }
            }
            const auto ownToken = expressionToken();
            return ownToken == token ? std::make_optional(const_cast<FunctionCallNode *>(this)) : std::nullopt;
        }

        std::shared_ptr<ASTNode> clone() override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override {
            ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
            if (genericType() && genericType() == sourceParam) {
                m_genericType = std::make_optional<std::shared_ptr<types::VariableType> >(genericParam);
            }

            for (const auto &arg: m_args) {
                arg->makeNonGeneric(scope, sourceParam, genericParam);
            }
        }

        void setNamespacePrefix(const std::vector<Token> &nsPrefix) {
            m_namespacePrefix = nsPrefix;
        }
    };
} // ast

#endif //ZEUS_LANG_FUNCTIONCALLNODE_H
