//
// Created by stefan on 29.08.25.
//

#include "../include/ast/ASTNode.h"

#include "types/Scope.h"
#include <sstream>

std::vector<std::string> split(const std::string &input, const char delimiter) {
    std::vector<std::string> result;
    std::stringstream ss(input);
    std::string token;
    while (std::getline(ss, token, delimiter)) {
        result.push_back(token);
    }
    return result;
}

std::string_view ltrim(const std::string_view input, const std::string_view delimiter) {
    const size_t start = input.find_first_not_of(delimiter);
    if (start == std::string_view::npos) {
        return {};
    }
    return input.substr(start, std::string_view::npos);
}

std::string_view rtrim(std::string_view input, std::string_view delimiter) {
    size_t end = input.find_last_not_of(delimiter);
    if (end == std::string_view::npos) {
        return {};
    }
    return input.substr(0, end + 1);
}

namespace ast {
    std::shared_ptr<types::VariableType> getOrMakeNonGenericType(const std::shared_ptr<types::VariableType> &sourceType,
                                                                 const std::shared_ptr<types::VariableType> &
                                                                 genericParam,
                                                                 std::shared_ptr<types::Scope> &scope) {
        if (!sourceType->isGeneric())
            return sourceType;
        const auto typeName = sourceType->rawTypeName() + "<" + genericParam->name() + ">";
        if (const auto nonGenericType = scope->getTypeByName(typeName, false))
            return nonGenericType.value();

        if (auto type = sourceType->makeNonGenericType(scope, {genericParam})) {
            scope->registerType(type.value());
            return type.value();
        }
        return nullptr;
    }

    std::optional<Token> ASTNode::blockCommentToken() const {
        return m_blockCommentToken;
    }

    void ASTNode::makeNonGeneric(std::shared_ptr<types::Scope> &scope,
                                 const std::shared_ptr<types::VariableType> &sourceParam,
                                 const std::shared_ptr<types::VariableType> &genericParam) {
        if (!m_expressionType.has_value()) {
            return;
        }
        if (m_expressionType.value() == sourceParam) {
            m_expressionType = genericParam;
        } else if (m_expressionType.value()->typeKind() == types::TypeKind::POINTER ||
                   m_expressionType.value()->typeKind() == types::TypeKind::ARRAY) {
            if (const auto ptrType = std::dynamic_pointer_cast<types::PointerType>(m_expressionType.value())) {
                if (ptrType->baseType() == sourceParam) {
                    auto newBaseType = genericParam;
                    const auto newPtrType = std::make_shared<types::PointerType>(
                        "*" + newBaseType->name(), newBaseType);
                    m_expressionType = newPtrType;
                }
            } else if (const auto refType = std::dynamic_pointer_cast<types::ReferenceType>(m_expressionType.value())) {
                if (refType->baseType() == sourceParam) {
                    auto newBaseType = genericParam;
                    const auto newPtrType = std::make_shared<types::ReferenceType>(
                        "&" + newBaseType->name(), newBaseType);
                    m_expressionType = newPtrType;
                } else if (refType->baseType()->isGeneric()) {
                    auto newBaseType = getOrMakeNonGenericType(refType->baseType(), genericParam, scope);
                    const auto newPtrType = std::make_shared<types::ReferenceType>(
                        "&" + newBaseType->name(), newBaseType);
                    m_expressionType = newPtrType;
                }
            }
        } else if (m_expressionType && expressionType().value()->isGeneric()) {
            auto newType = getOrMakeNonGenericType(m_expressionType.value(), genericParam, scope);
            m_expressionType = newType;
        }
    }

    printer::PrintNode ASTNode::printNode(printer::PrintNode &parentNode) {
        return parentNode.print("UnknownNode", expressionToken().lexical(), expressionToken().source_location,
                                expressionType());
    }

    void ASTNode::setBlockCommentToken(const Token &token) {
        m_blockCommentToken = token;
    }


    std::optional<std::string> ASTNode::blockCommentMarkdown() const {
        if (!m_blockCommentToken)
            return std::nullopt;
        std::stringstream result;
        for (const auto &line: split(m_blockCommentToken.value().lexical(), '\n')) {
            auto trimmed = ltrim(line, " \t/*");
            if (!trimmed.empty()) {
                if (trimmed[0] == '@') {
                    result << "**";
                    auto parts = split(std::string(trimmed), ' ');
                    for (size_t i = 0; i < parts.size(); ++i) {
                        result << parts[i];
                        if (i == 0) {
                            result << "**";
                        }
                        if (i != parts.size() - 1) {
                            result << " ";
                        }
                    }
                    result << "\n";
                } else {
                    result << trimmed;
                }
            }
            result << "\n";
        }
        auto r = result.str();
        return std::string(ltrim(rtrim(r, " \n"), " \n"));
    }
} // ast
