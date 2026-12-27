#pragma once

#include <memory>
#include <optional>

#include "ASTNode.h"
#include "DestructureStruct.h"
#include "DestructureTuple.h"
#include "lexer/Lexer.h"

namespace ast {
    struct MatchCase {
        std::vector<std::shared_ptr<ASTNode> > matchKeys;
        std::shared_ptr<ASTNode> expression;
    };

    class MatchExpression final : public ASTNode {
    private:
        std::shared_ptr<ASTNode> m_accessNode;
        std::vector<MatchCase> m_matchCases;

    public:
        explicit MatchExpression(Token name, std::shared_ptr<ASTNode> accessNode,
                                 std::vector<MatchCase> matchCases);

        [[nodiscard]] ASTNode *accessNode() const;

        ~MatchExpression() override;

        MatchExpression(MatchExpression &&) noexcept;

        MatchExpression(const MatchExpression &) = delete;

        MatchExpression &operator=(MatchExpression &&) = delete;

        MatchExpression &operator=(const MatchExpression &) = delete;

        [[nodiscard]] bool constant() const override;

        std::vector<MatchCase> &matchCases();

        [[nodiscard]] std::optional<ASTNode *> getNodeByToken(const Token &token) const override;

        std::shared_ptr<ASTNode> clone() override;

        [[nodiscard]] bool hasReturnStatement() const override;

        void makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                            const std::shared_ptr<types::VariableType> &sourceParam,
                            const std::shared_ptr<types::VariableType> &genericParam) override;

        printer::PrintNode printNode(printer::PrintNode &parentNode) override;
    };
} // ast
