#include "ast/LambdaExpression.h"

ast::LambdaExpression::LambdaExpression(const Token &functionName, Token lastDeclarationToken,
                                        const std::vector<FunctionArgument> &args,
                                        std::optional<std::shared_ptr<RawType> > returnType,
                                        std::shared_ptr<BlockNode> blockNode,
                                        std::vector<std::shared_ptr<RawAnnotation> >
                                        annotations) : FunctionDefinitionBase(functionName,
                                                                              std::move(lastDeclarationToken), args,
                                                                              std::move(returnType),
                                                                              std::move(annotations),
                                                                              VisibilityModifier::PRIVATE),
                                                       m_blockNode(std::move(blockNode)) {
    setFunctionName("fn");
}

std::shared_ptr<ast::FunctionDefinitionBase> ast::LambdaExpression::cloneFunction() {
    auto returnTypeClone = returnType().has_value()
                               ? std::make_optional<std::shared_ptr<RawType> >(returnType().value()->clone())
                               : std::nullopt;
    auto block = m_blockNode->cloneBlock();
    std::vector<std::shared_ptr<RawAnnotation> > annotationsClones;
    for (const auto &annotation: rawAnnotations()) {
        annotationsClones.push_back(annotation->cloneAnnotation());
    }
    auto cloneNode = std::make_shared<LambdaExpression>(expressionToken(),
                                                        lastDeclarationToken(),
                                                        args(),
                                                        std::move(returnTypeClone),
                                                        std::move(block),
                                                        std::move(annotationsClones));
    if (expressionType())
        cloneNode->setExpressionType(expressionType().value());
    if (resolvedReturnType())
        cloneNode->setResolvedReturnType(resolvedReturnType().value());
    cloneNode->setModulePath(modulePath());
    return std::move(cloneNode);
}

std::shared_ptr<ast::ASTNode> ast::LambdaExpression::clone() {
    return cloneFunction();
}

ast::BlockNode *ast::LambdaExpression::block() const { return m_blockNode.get(); }

bool ast::LambdaExpression::isMethod() const {
    return false;
}

printer::PrintNode ast::LambdaExpression::printNode(printer::PrintNode &parentNode) {
    auto node = parentNode.print("FunctionDefinition", "lambda",
                                 expressionToken().source_location, asFunctionType());
    for (const auto &arg: args()) {
        auto argNode = node.print("FnArg", arg.name.lexical(),
                                  arg.name.source_location, arg.type);
    }
    m_blockNode->printNode(node);
    return node;
}
