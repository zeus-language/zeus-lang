#include "ast/StructDeclaration.h"

#include "ast/FunctionDefinition.h"

namespace ast {
    StructDeclaration::StructDeclaration(Token name, std::vector<StructField> fields,
                                         std::vector<std::shared_ptr<ast::FunctionDefinition> > methods,
                                         std::vector<Token> interfaceNames,
                                         const std::vector<Token> &genericParams) : ASTNode(std::move(name),
            NodeType::STRUCT_DECLARATION),
        m_interfaceNames(std::move(interfaceNames)),
        m_fields(std::move(fields)),
        m_methods(std::move(methods)),
        m_genericParams(genericParams) {
    }

    StructDeclaration::~StructDeclaration() = default;

    StructDeclaration::StructDeclaration(StructDeclaration &&) noexcept = default;

    const std::vector<StructField> &StructDeclaration::fields() const { return m_fields; }

    std::vector<std::shared_ptr<ast::FunctionDefinition> > &StructDeclaration::methods() { return m_methods; }

    const std::vector<Token> &StructDeclaration::genericParams() const { return m_genericParams; }

    std::optional<ASTNode *> StructDeclaration::getNodeByToken(const Token &token) const {
        if (expressionToken() == token) {
            return const_cast<StructDeclaration *>(this);
        }
        for (const auto &field: m_fields) {
            if (field.name == token) {
                return const_cast<StructDeclaration *>(this);
            }
        }
        for (const auto &method: m_methods) {
            if (const auto result = method->getNodeByToken(token)) {
                return result;
            }
        }
        return std::nullopt;
    }

    printer::PrintNode StructDeclaration::printNode(printer::PrintNode &parentNode) {
        auto declNode = parentNode.print("StructDeclaration", expressionToken().lexical(),
                                         expressionToken().source_location, expressionType());
        declNode.printComment(blockCommentToken());
        for (auto &interface: m_interfaceNames) {
            std::ignore = declNode.print("Interface", interface.lexical(), interface.source_location);
        }
        for (const auto &field: m_fields) {
            std::ignore = declNode.print("FieldDeclaration", field.name.lexical(), field.name.source_location);
        }
        for (const auto &method: m_methods) {
            method->printNode(declNode);
        }
        return declNode;
    }

    std::vector<Token> &StructDeclaration::interfaceNames() {
        return m_interfaceNames;
    }

    std::shared_ptr<ASTNode> StructDeclaration::clone() {
        std::vector<StructField> fieldsClone;
        fieldsClone.reserve(m_fields.size());
        for (const auto &field: m_fields) {
            fieldsClone.push_back(StructField{
                .name = field.name,
                .type = field.type->clone()
            });
        }
        std::vector<std::shared_ptr<ast::FunctionDefinition> > methodsClone;
        methodsClone.reserve(m_methods.size());
        for (const auto &method: m_methods) {
            methodsClone.push_back(method->cloneFunction2());
        }
        auto cloneNode = std::make_shared<StructDeclaration>(expressionToken(),
                                                             std::move(fieldsClone),
                                                             std::move(methodsClone),
                                                             m_interfaceNames,
                                                             m_genericParams);
        if (expressionType())
            cloneNode->setExpressionType(expressionType().value());
        return std::move(cloneNode);
    }
}
