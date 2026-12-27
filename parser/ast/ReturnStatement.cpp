//
// Created by stefan on 29.08.25.
//

#include "ast/ReturnStatement.h"

namespace ast {
    ReturnStatement::ReturnStatement(Token returnToken, const std::shared_ptr<ASTNode> &returnValue)
        : ASTNode(std::move(returnToken), NodeType::RETURN), m_returnValue(returnValue) {
    }

    void ReturnStatement::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                         const std::shared_ptr<types::VariableType> &sourceParam,
                                         const std::shared_ptr<types::VariableType> &genericParam) {
        ASTNode::makeNonGeneric(scope, sourceParam, genericParam);
        if (m_returnValue) {
            m_returnValue->makeNonGeneric(scope, sourceParam, genericParam);
        }
    }

    printer::PrintNode ReturnStatement::printNode(printer::PrintNode &parentNode) {
        auto returnNode = parentNode.print("ReturnStatement", expressionToken().lexical(),
                                           expressionToken().source_location, expressionType());
        if (m_returnValue) {
            m_returnValue->printNode(returnNode);
        }
        return returnNode;
    }
} // ast
