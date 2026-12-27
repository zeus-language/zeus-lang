#pragma once

#include <memory>
#include <vector>

#include "ASTNode.h"
#include "lexer/Lexer.h"

namespace ast {
    class MethodCallNode : public ASTNode {
        std::shared_ptr<ASTNode> m_instanceNode;
        std::vector<std::shared_ptr<ASTNode> > m_args;

    public:
        explicit MethodCallNode(Token functionName, std::shared_ptr<ASTNode> instanceNode,
                                std::vector<std::shared_ptr<ASTNode> > args);

        ~MethodCallNode() override;

        [[nodiscard]] std::string functionName() const;


        std::vector<std::shared_ptr<ASTNode> > &args();

        [[nodiscard]] std::string functionSignature() const;


        MethodCallNode(MethodCallNode &&) noexcept;

        MethodCallNode(const MethodCallNode &) = delete;

        MethodCallNode &operator=(MethodCallNode &&) = delete;

        MethodCallNode &operator=(const MethodCallNode &) = delete;

        [[nodiscard]] ast::ASTNode *instanceNode() const;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
