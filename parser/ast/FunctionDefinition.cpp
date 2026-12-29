//
// Created by stefan on 29.08.25.
//

#include "ast/FunctionDefinition.h"

#include "ast/ReferenceAccess.h"

namespace ast {
    FunctionDefinition::FunctionDefinition(const Token &functionName, Token lastDeclarationToken,
                                           std::vector<FunctionArgument> args,
                                           std::optional<std::shared_ptr<RawType> > returnType,
                                           std::shared_ptr<BlockNode> blockNode,
                                           std::optional<Token> genericParam,
                                           std::vector<std::shared_ptr<RawAnnotation> > annotations,
                                           const VisibilityModifier visibilityModifier)
        : FunctionDefinitionBase(functionName, std::move(lastDeclarationToken), std::move(args), std::move(returnType),
                                 std::move(annotations), visibilityModifier),
          m_blockNode(std::move(blockNode)), genericParam(std::move(genericParam)) {
    }

    FunctionDefinition::~FunctionDefinition() {
        m_blockNode.reset();
        m_parentStruct = nullptr;
    }

    std::optional<ASTNode *> FunctionDefinition::getVariableDefinition(const Token &token) const {
        if (auto accessNode = m_blockNode->getVariableDefinition(token.lexical()); accessNode.has_value()) {
            return accessNode;
        }

        for (const auto &arg: args()) {
            if (arg.name == token) {
                return std::make_optional<ASTNode *>(const_cast<FunctionDefinition *>(this));
            }
        }
        return std::nullopt;
    }

    bool FunctionDefinition::hasReturnStatement() const {
        return m_blockNode->hasReturnStatement();
    }

    std::shared_ptr<ast::FunctionDefinitionBase> FunctionDefinition::cloneFunction() {
        return cloneFunction2();
    }

    std::shared_ptr<ast::FunctionDefinition> FunctionDefinition::cloneFunction2() {
        auto returnTypeClone = returnType().has_value()
                                   ? std::make_optional<std::shared_ptr<RawType> >(returnType().value()->clone())
                                   : std::nullopt;
        auto block = m_blockNode->cloneBlock();
        std::vector<std::shared_ptr<RawAnnotation> > annotationsClones;
        for (const auto &annotation: rawAnnotations()) {
            annotationsClones.push_back(annotation->cloneAnnotation());
        }
        auto cloneNode = std::make_shared<FunctionDefinition>(expressionToken(),
                                                              lastDeclarationToken(),
                                                              args(),
                                                              std::move(returnTypeClone),
                                                              std::move(block),
                                                              genericParam,
                                                              std::move(annotationsClones),
                                                              visibilityModifier());
        if (expressionType())
            cloneNode->setExpressionType(expressionType().value());
        if (resolvedReturnType())
            cloneNode->setResolvedReturnType(resolvedReturnType().value());
        for (const auto &annotation: annotations()) {
            cloneNode->addAnnotation(annotation);
        }
        cloneNode->setModulePath(modulePath());
        return std::move(cloneNode);
    }

    bool FunctionDefinition::isMethod() const {
        return m_parentStruct != nullptr;
    }

    std::optional<ASTNode *> FunctionDefinition::getNodeByToken(const Token &token) const {
        if (const auto result = FunctionDefinitionBase::getNodeByToken(token)) {
            return result;
        }
        for (const auto &arg: args()) {
            if (arg.name == token) {
                return std::make_optional<ASTNode *>(const_cast<FunctionDefinition *>(this));
            }
        }
        if (const auto result = block()->getNodeByToken(token)) {
            return result;
        }
        return std::nullopt;
    }

    std::vector<std::shared_ptr<types::VariableType> > FunctionDefinition::matchingTypes(const std::string &name) {
        auto matches = FunctionDefinitionBase::matchingTypes(name);
        for (const auto &stmt: m_blockNode->statements()) {
            if (stmt->expressionType() && stmt->expressionType().value()->rawTypeName() == name)
                matches.push_back(stmt->expressionType().value());
        }
        return matches;
    }

    printer::PrintNode FunctionDefinition::printNode(printer::PrintNode &parentNode) {
        auto node = parentNode.print("FunctionDefinition", expressionToken().lexical(),
                                     expressionToken().source_location, asFunctionType());
        node.printComment(blockCommentToken());
        for (const auto &arg: args()) {
            auto argNode = node.print("FnArg", arg.name.lexical(),
                                      arg.name.source_location, arg.type);
        }
        m_blockNode->printNode(node);
        return node;
    }
} // ast
