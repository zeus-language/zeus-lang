#pragma once
#include "ASTNode.h"
#include "FunctionDefinitionBase.h"

namespace ast {
    class LambdaExpression : public FunctionDefinitionBase {
        std::shared_ptr<BlockNode> m_blockNode;

    public:
        LambdaExpression(const Token &functionName, Token lastDeclarationToken,
                         const std::vector<FunctionArgument> &args,
                         std::optional<std::shared_ptr<RawType> > returnType,
                         std::shared_ptr<BlockNode> blockNode,
                         std::vector<std::shared_ptr<RawAnnotation> > annotations);


        [[nodiscard]] std::shared_ptr<ast::FunctionDefinitionBase> cloneFunction() override;

        std::shared_ptr<ASTNode> clone() override;


        [[nodiscard]] BlockNode *block() const;

        [[nodiscard]] bool isMethod() const override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
