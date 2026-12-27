#pragma once


#include <memory>
#include <optional>

#include "ASTNode.h"
#include "OperatorNode.h"
#include "lexer/Lexer.h"

namespace ast {
    enum class CMPOperator { GREATER, LESS, GREATER_EQUAL, LESS_EQUAL, EQUALS, NOT_EQUALS };

    class Comparison final : public OperatorNode {
    private:
        CMPOperator m_operator;

    public:
        explicit Comparison(Token name, CMPOperator op, std::shared_ptr<ASTNode> lhs,
                            std::shared_ptr<ASTNode> rhs);

        ~Comparison() override;

        [[nodiscard]] CMPOperator cmpoperator() const;


        [[nodiscard]] std::string operatorFunctionName() const override;

        Comparison(Comparison &&) = delete;

        Comparison(const Comparison &) = delete;

        Comparison &operator=(Comparison &&) = delete;

        Comparison &operator=(const Comparison &) = delete;

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
