#include "types/TypeChecker.h"

#include <cassert>
#include <cmath>
#include <ranges>
#include <set>

#include "dbg_assert.h"
#include "ast/ArrayAccess.h"
#include "ast/ArrayAssignment.h"
#include "ast/ArrayInitializer.h"
#include "ast/ArrayRepeatInitializer.h"
#include "ast/BinaryAssignmentExpression.h"
#include "ast/BinaryExpression.h"
#include "ast/BreakStatement.h"
#include "ast/Comparison.h"
#include "ast/ContinueStatement.h"
#include "ast/DeferStatement.h"
#include "ast/DerefNode.h"
#include "ast/DestructureStruct.h"
#include "ast/DestructureTuple.h"
#include "ast/EnumAccess.h"
#include "ast/EnumValue.h"
#include "ast/EnumDeclaration.h"
#include "ast/ExternFunctionDefinition.h"
#include "ast/FieldAccess.h"
#include "ast/FieldAssignment.h"
#include "ast/ForLoop.h"
#include "ast/FunctionCallNode.h"
#include "ast/FunctionDefinition.h"
#include "ast/IfCondition.h"
#include "ast/IfMacro.h"
#include "ast/InterfaceDeclaration.h"
#include "ast/InterpolatedString.h"
#include "ast/LambdaExpression.h"
#include "ast/LogicalExpression.h"
#include "ast/MatchExpression.h"
#include "ast/MethodCallNode.h"
#include "ast/NumberConstant.h"
#include "ast/RangeExpression.h"
#include "ast/ReferenceAccess.h"
#include "ast/ReturnStatement.h"
#include "ast/StringConstant.h"
#include "ast/RawStringConstant.h"
#include "ast/StructDeclaration.h"
#include "ast/StructInitialization.h"
#include "ast/TypeCast.h"
#include "ast/TypeDefinition.h"
#include "ast/UnionDeclaration.h"
#include "ast/VariableAccess.h"
#include "ast/VariableAssignment.h"
#include "ast/VariableDeclaration.h"
#include "ast/WhileLoop.h"
#include "types/Scope.h"
#include "types/TypeResolver.h"

namespace types {
    struct Context {
        std::set<parser::ParserMessasge> messages;
        TypeCheckOptions options;
        std::shared_ptr<parser::Module> module;
        std::shared_ptr<Scope> currentScope = std::make_shared<Scope>();
        ast::FunctionDefinitionBase *currentFunction = nullptr;
        types::TypeRegistry typeRegistry;

        [[nodiscard]] std::vector<ast::FunctionDefinitionBase *> findFunctionsByName(const std::string &path,
            const std::string &name, const bool includePrivate) const {
            std::vector<ast::FunctionDefinitionBase *> result;
            const std::optional<std::string> aliasName = module->aliasName.has_value()
                                                             ? std::make_optional(module->aliasName.value() + "::")
                                                             : std::nullopt;

            for (const auto &f: module->functions) {
                if (f->functionName() == name and (
                        f->modulePathName() == path or f->modulePathName() == module->modulePathName()
                        or (aliasName and path == aliasName.value())
                        or (path.empty() and !aliasName)
                    )) {
                    result.emplace_back(f.get());
                }
            }

            for (const auto &m: module->modules) {
                std::optional<std::string> aliasName2 = m->aliasName.has_value()
                                                            ? std::make_optional(m->aliasName.value() + "::")
                                                            : std::nullopt;
                if (m->modulePathName() == path or (aliasName2 and path == aliasName2.value())
                    or (path.empty() and !aliasName2)
                ) {
                    for (const auto &node: m->functions) {
                        if (node->functionName() == name and (
                                node->visibilityModifier() == ast::VisibilityModifier::PUBLIC or includePrivate)) {
                            result.emplace_back(node.get());
                        }
                    }
                }
            }

            return result;
        }

        void endScope(bool closeScope = true) {
            if (options.checkUsage) {
                for (auto &var: currentScope->unusedVariables()) {
                    messages.insert(parser::ParserMessasge{
                        .outputType = parser::OutputType::WARN,
                        .token = var.nameToken,
                        .message = "The variable '" + var.name() + "' was not used."
                    });
                }
                for (auto &func: currentScope->unusedFunctions()) {
                    messages.insert(parser::ParserMessasge{
                        .outputType = parser::OutputType::WARN,
                        .token = func.name,
                        .message = "The function '" + func.signature + "' was not used."
                    });
                }
            }
            if (closeScope)
                currentScope = currentScope->parentScope();
        }

        std::shared_ptr<Scope> rootScope2(const std::shared_ptr<Scope> &current) {
            if (current->parentScope() != nullptr) {
                return rootScope2(current->parentScope());
            }
            return current;
        }

        std::shared_ptr<Scope> rootScope() {
            return rootScope2(currentScope);
        }
    };

    static bool to_bool(const Constant &constant) {
        if (std::holds_alternative<ast::NumberValue>(constant)) {
            const auto value = std::get<ast::NumberValue>(constant);
            if (std::holds_alternative<int64_t>(value)) {
                return std::get<int64_t>(value) != 0;
            } else if (std::holds_alternative<uint64_t>(value)) {
                return std::get<uint64_t>(value) != 0;
            } else if (std::holds_alternative<double>(value)) {
                return std::get<double>(value) != 0.0;
            } else if (std::holds_alternative<float>(value)) {
                return std::get<float>(value) != 0.0f;
            } else if (std::holds_alternative<bool>(value)) {
                return std::get<bool>(value);
            } else {
                throw std::runtime_error("Invalid type for boolean conversion");
            }
        } else if (std::holds_alternative<std::string>(constant)) {
            return !std::get<std::string>(constant).empty();
        }
        assert(false && "unknown alternative in constant");
    }

    static ast::NumberValue boolValue(bool value) {
        return {value};
    }

    ast::NumberValue operator+(const ast::NumberValue &lhs, const ast::NumberValue &rhs) {
        if (std::holds_alternative<int64_t>(lhs) && std::holds_alternative<int64_t>(rhs)) {
            return std::get<int64_t>(lhs) + std::get<int64_t>(rhs);
        } else if (std::holds_alternative<uint64_t>(lhs) && std::holds_alternative<uint64_t>(rhs)) {
            return std::get<uint64_t>(lhs) + std::get<uint64_t>(rhs);
        } else if (std::holds_alternative<double>(lhs) && std::holds_alternative<double>(rhs)) {
            return std::get<double>(lhs) + std::get<double>(rhs);
        } else if (std::holds_alternative<float>(lhs) && std::holds_alternative<float>(rhs)) {
            return std::get<float>(lhs) + std::get<float>(rhs);
        } else if (std::holds_alternative<bool>(lhs) && std::holds_alternative<bool>(rhs)) {
            return static_cast<bool>(std::get<bool>(lhs) + std::get<bool>(rhs));
        } else {
            throw std::runtime_error("Invalid types for addition");
        }
    }

    std::optional<Constant> evalConstantExpression(ast::ASTNode *node, Context &context) {
        if (const auto numberConst = dynamic_cast<ast::NumberConstant *>(node)) {
            switch (numberConst->numberType()) {
                case ast::NumberType::INTEGER:
                case ast::NumberType::HEX_NUMBER:
                case ast::NumberType::BIN_NUMBER:
                case ast::NumberType::OCT_NUMBER:
                case ast::NumberType::FLOAT:
                case ast::NumberType::CHAR:
                case ast::NumberType::BOOLEAN:
                    return numberConst->value();
                default:
                    return std::nullopt;
            }
        } else if (auto enumConstant = dynamic_cast<ast::EnumAccess *>(node)) {
            if (!enumConstant->expressionType())
                return std::nullopt;
            auto type = std::dynamic_pointer_cast<EnumType>(enumConstant->expressionType().value());
            return type->getVariantByName(enumConstant->variantName().lexical()).value().value;
        } else if (auto stringConst = dynamic_cast<ast::StringConstant *>(node)) {
            return stringConst->value();
        } else if (auto rawStringConst = dynamic_cast<ast::RawStringConstant *>(node)) {
            return rawStringConst->value();
        } else if (auto binExpr = dynamic_cast<ast::BinaryExpression *>(node)) {
            auto lhs = (binExpr->lhs()) ? evalConstantExpression(binExpr->lhs().value(), context) : std::nullopt;
            auto rhs = evalConstantExpression(binExpr->rhs(), context);
            if (!lhs or !rhs)
                return std::nullopt;
            switch (binExpr->binoperator()) {
                case ast::BinaryOperator::ADD:
                    return std::get<ast::NumberValue>(lhs.value()) + std::get<ast::NumberValue>(
                               rhs.value());
                case ast::BinaryOperator::SUB:
                    break;
                case ast::BinaryOperator::MUL:
                    break;
                case ast::BinaryOperator::DIV:
                    break;
                case ast::BinaryOperator::MOD:
                    break;
                case ast::BinaryOperator::POW:
                    break;
            }
        } else if (auto expr = dynamic_cast<ast::LogicalExpression *>(node)) {
            switch (expr->logical_operator()) {
                case ast::LogicalOperator::AND: {
                    auto lhs = evalConstantExpression(expr->lhs(), context);
                    auto rhs = evalConstantExpression(expr->rhs(), context);
                    if (lhs and rhs)
                        return to_bool(lhs.value()) and to_bool(rhs.value());
                }
                case ast::LogicalOperator::OR: {
                    auto lhs = evalConstantExpression(expr->lhs(), context);
                    auto rhs = evalConstantExpression(expr->rhs(), context);
                    if (lhs and rhs)
                        return to_bool(lhs.value()) or to_bool(rhs.value());
                }
                case ast::LogicalOperator::NOT: {
                    auto rhs = evalConstantExpression(expr->rhs(), context);
                    if (rhs)
                        return not to_bool(rhs.value());
                }
                case ast::LogicalOperator::XOR:
                    break;
            }
        } else if (auto condition = dynamic_cast<ast::Comparison *>(node)) {
            switch (condition->cmpoperator()) {
                case ast::CMPOperator::GREATER:
                    break;
                case ast::CMPOperator::LESS:
                    break;
                case ast::CMPOperator::GREATER_EQUAL:
                    break;
                case ast::CMPOperator::LESS_EQUAL:
                    break;
                case ast::CMPOperator::EQUALS: {
                    auto lhs = evalConstantExpression(condition->lhs().value(), context);
                    auto rhs = evalConstantExpression(condition->rhs(), context);
                    if (lhs and rhs)
                        return lhs.value() == rhs.value();
                }
                break;
                case ast::CMPOperator::NOT_EQUALS:
                    break;
            }
        } else if (auto varAccess = dynamic_cast<ast::VariableAccess *>(node)) {
            auto var = context.currentScope->findVariable(varAccess->expressionToken().lexical());
            if (var && var->value) {
                return var->value;
            }
        }
        return std::nullopt;
    }

    std::shared_ptr<types::Annotation> resolveAnnotation(
        const ast::RawAnnotation *rawAnnotation,
        Context &context) {
        if (rawAnnotation->name() == "extern") {
            auto libName = rawAnnotation->getArgumentByName("libname");
            auto funcname = rawAnnotation->getArgumentByName("funcname");
            std::optional<std::string> funcNameValue;
            if (funcname) {
                if (auto value = evalConstantExpression(funcname->get(), context)) {
                    if (!std::holds_alternative<std::string>(value.value())) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            rawAnnotation->expressionToken(),
                            "Expected string constant for 'funcname' argument in 'extern' annotation!"
                        });
                        return nullptr;
                    }
                    funcNameValue = std::get<std::string>(value.value());
                } else {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        rawAnnotation->expressionToken(),
                        "Failed to evaluate constant expression for 'funcname' argument in 'external' annotation!"
                    });
                    return nullptr;
                }
            }
            if (libName) {
                if (auto constValue = evalConstantExpression(libName->get(), context)) {
                    if (std::holds_alternative<std::string>(constValue.value())) {
                        return std::make_shared<types::ExternalAnnotation>(
                            std::get<std::string>(constValue.value()), funcNameValue);
                    } else {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            rawAnnotation->expressionToken(),
                            "Expected string constant for 'libname' argument in 'external' annotation!"
                        });
                        return nullptr;
                    }
                } else {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        rawAnnotation->expressionToken(),
                        "Failed to evaluate constant expression for 'libname' argument in 'external' annotation!"
                    });
                    return nullptr;
                }
            }
            return nullptr;
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                rawAnnotation->expressionToken(),
                "Unknown annotation '" + rawAnnotation->name() + "'!"
            });
            return nullptr;
        }
    }

    void type_check_funcdef(ast::FunctionDefinition *node, Context &context);

    void type_check(ast::ExternFunctionDefinition *node, Context &context);

    void type_check_funcall(ast::FunctionCallNode *node, Context &context);

    void type_check(const ast::VariableAssignment *node, Context &context);

    void type_check(ast::VariableAccess *node, Context &context);

    void type_check(ast::VariableDeclaration *node, Context &context);

    void type_check(ast::ReturnStatement *node, Context &context);

    void type_check(ast::BinaryExpression *node, Context &context);

    void type_check(ast::IfCondition *node, Context &context);

    void type_check(ast::Comparison *node, Context &context);

    void type_check(const ast::WhileLoop *node, Context &context);

    void type_check(ast::ForLoop *node, Context &context);

    void type_check(ast::ArrayInitializer *node, Context &context);

    void type_check(ast::ArrayRepeatInitializer *node, Context &context);

    void type_check(ast::ArrayAccess *node, Context &context);

    void type_check(ast::ArrayAssignment *node, Context &context);

    void type_check(ast::LogicalExpression *node, Context &context);

    void type_check(ast::TypeCast *node, Context &context);

    void type_check(ast::StructInitialization *node, Context &context);

    void type_check_field_access(ast::FieldAccess *node, Context &context);

    void type_check_field_assign(ast::FieldAssignment *node, Context &context);

    void type_check(ast::ReferenceAccess *node, Context &context);

    void type_check(ast::MatchExpression *node, Context &context);

    void type_check(ast::RangeExpression *node, Context &context);

    void type_check(ast::EnumAccess *node, Context &context);

    void type_check(ast::EnumValue *node, Context &context);

    void type_check(ast::MethodCallNode *node, Context &context);

    void type_check(ast::BlockNode *node, Context &context);

    void type_check(ast::DeferStatement *node, Context &context);

    void type_check_lambda(ast::LambdaExpression *node, Context &context);

    void type_check(ast::InterpolatedString *node, Context &context);

    void type_check_funcsig(ast::FunctionSignature *node, Context &context);

    void type_check(ast::BreakStatement *node, Context &context) {
    }

    void type_check(ast::ContinueStatement *node, Context &context) {
    }

    void type_check(ast::DestructureStruct *node, Context &context);

    void type_check(ast::DestructureTuple *node, Context &context);

    void type_check_binary_assign(ast::BinaryAssignmentExpression *node, Context &context);


    void type_check_typedef(ast::TypeDefinition *node, Context &context) {
        auto type = resolveFromRawType(node->getType().get(), context.currentScope, true);
        if (!type) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Failed to resolve type for type definition '" + node->getType()->fullTypeName() + "'!"
            });
            return;
        }

        if (node->expressionType()) {
            node->setExpressionType(type.value());
        }
        context.currentScope->registerType(type.value());
        context.currentScope->registerTypeAlias(node->expressionToken().lexical(), type.value());
    }

    void type_check(ast::StringConstant *node, const Context &context) {
        const auto u8Type = context.currentScope->getTypeByName("u8").value();

        node->setExpressionType(
            context.currentScope->getSliceType(u8Type).value()
        );
    }

    void type_check(ast::RawStringConstant *node, const Context &context) {
        const auto u8Type = context.currentScope->getTypeByName("u8").value();

        node->setExpressionType(
            context.currentScope->getArrayType(u8Type, node->value().size()).value());
    }

    void type_check(ast::NumberConstant *node, Context &context) {
        if (const auto rawType = node->rawType()) {
            const auto type = resolveFromRawType(rawType.value(), context.currentScope, false);
            if (type.has_value()) {
                node->setExpressionType(type.value());
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = rawType.value()->typeToken,
                    .message = "The number constant has an unknown type suffix"
                });
            }
            return;
        }
        switch (node->numberType()) {
            case ast::NumberType::INTEGER: {
                if (node->numBits() == 32) {
                    node->setExpressionType(context.currentScope->getTypeByName("i32").value());
                } else {
                    node->setExpressionType(context.currentScope->getTypeByName("i64").value());
                }
            }
            break;
            case ast::NumberType::HEX_NUMBER:
            case ast::NumberType::OCT_NUMBER:
            case ast::NumberType::BIN_NUMBER: {
                if (node->numBits() == 32) {
                    node->setExpressionType(context.currentScope->getTypeByName("u32").value());
                } else {
                    node->setExpressionType(context.currentScope->getTypeByName("u64").value());
                }
            }
            break;
            case ast::NumberType::FLOAT:
                node->setExpressionType(context.currentScope->getTypeByName("float").value());
                break;
            case ast::NumberType::DOUBLE:
                node->setExpressionType(context.currentScope->getTypeByName("double").value());
                break;
            case ast::NumberType::CHAR:
                node->setExpressionType(context.currentScope->getTypeByName("u8").value());
                break;
            case ast::NumberType::BOOLEAN:
                node->setExpressionType(context.currentScope->getTypeByName("bool").value());
                break;
            case ast::NumberType::NULLPTR:
                node->setExpressionType(
                    context.currentScope->getNullPointerType());
                break;
            default:
                assert(false && "Unknown number type");
        }
    }

    void type_check_deref(ast::DerefNode *node, Context &context);


    void type_check_base(ast::ASTNode *node, Context &context) {
        if (node && node->expressionType().has_value())
            return;
        if (const auto funcDef = dynamic_cast<ast::FunctionDefinition *>(node)) {
            return type_check_funcdef(funcDef, context);
        }
        if (const auto block = dynamic_cast<ast::BlockNode *>(node)) {
            return type_check(block, context);
        }
        if (const auto funcDef = dynamic_cast<ast::ExternFunctionDefinition *>(node)) {
            return type_check(funcDef, context);
        }
        if (const auto funcDef = dynamic_cast<ast::FunctionSignature *>(node)) {
            return type_check_funcsig(funcDef, context);
        }
        if (const auto varAssign = dynamic_cast<ast::VariableAssignment *>(node)) {
            return type_check(varAssign, context);
        }
        if (const auto varDecl = dynamic_cast<ast::VariableDeclaration *>(node)) {
            return type_check(varDecl, context);
        }
        if (const auto returnStmt = dynamic_cast<ast::ReturnStatement *>(node)) {
            return type_check(returnStmt, context);
        }
        if (const auto funcCall = dynamic_cast<ast::FunctionCallNode *>(node)) {
            return type_check_funcall(funcCall, context);
        }
        if (const auto number = dynamic_cast<ast::NumberConstant *>(node)) {
            return type_check(number, context);
        }
        if (const auto string = dynamic_cast<ast::StringConstant *>(node)) {
            return type_check(string, context);
        }
        if (const auto string = dynamic_cast<ast::RawStringConstant *>(node)) {
            return type_check(string, context);
        }
        if (const auto binExpr = dynamic_cast<ast::BinaryExpression *>(node)) {
            return type_check(binExpr, context);
        }
        if (const auto varAccess = dynamic_cast<ast::VariableAccess *>(node)) {
            return type_check(varAccess, context);
        }
        if (const auto ifCond = dynamic_cast<ast::IfCondition *>(node)) {
            return type_check(ifCond, context);
        }
        if (const auto comp = dynamic_cast<ast::Comparison *>(node)) {
            return type_check(comp, context);
        }
        if (const auto whileLoop = dynamic_cast<ast::WhileLoop *>(node)) {
            return type_check(whileLoop, context);
        }
        if (const auto forLoop = dynamic_cast<ast::ForLoop *>(node)) {
            return type_check(forLoop, context);
        }
        if (const auto breakStmt = dynamic_cast<ast::BreakStatement *>(node)) {
            return type_check(breakStmt, context);
        }
        if (const auto continueStmt = dynamic_cast<ast::ContinueStatement *>(node)) {
            return type_check(continueStmt, context);
        }
        if (const auto arrayInit = dynamic_cast<ast::ArrayInitializer *>(node)) {
            return type_check(arrayInit, context);
        }
        if (const auto arrayAccess = dynamic_cast<ast::ArrayAccess *>(node)) {
            return type_check(arrayAccess, context);
        }
        if (const auto arrayAssign = dynamic_cast<ast::ArrayAssignment *>(node)) {
            return type_check(arrayAssign, context);
        }
        if (const auto logExpr = dynamic_cast<ast::LogicalExpression *>(node)) {
            return type_check(logExpr, context);
        }
        if (const auto typeCast = dynamic_cast<ast::TypeCast *>(node)) {
            return type_check(typeCast, context);
        }
        if (dynamic_cast<ast::StructDeclaration *>(node)) {
            return;
        }
        if (dynamic_cast<ast::InterfaceDeclaration *>(node)) {
            return;
        }
        if (dynamic_cast<ast::EnumDeclaration *>(node)) {
            return;
        }
        if (const auto structInit = dynamic_cast<ast::StructInitialization *>(node)) {
            return type_check(structInit, context);
        }
        if (const auto fieldAccess = dynamic_cast<ast::FieldAccess *>(node)) {
            return type_check_field_access(fieldAccess, context);
        }
        if (const auto fieldAssign = dynamic_cast<ast::FieldAssignment *>(node)) {
            return type_check_field_assign(fieldAssign, context);
        }
        if (const auto refAccess = dynamic_cast<ast::ReferenceAccess *>(node)) {
            return type_check(refAccess, context);
        }

        if (const auto matchExpr = dynamic_cast<ast::MatchExpression *>(node)) {
            return type_check(matchExpr, context);
        }
        if (const auto rangeExpr = dynamic_cast<ast::RangeExpression *>(node)) {
            return type_check(rangeExpr, context);
        }
        if (const auto enumAccess = dynamic_cast<ast::EnumAccess *>(node)) {
            return type_check(enumAccess, context);
        }
        if (const auto enumValue = dynamic_cast<ast::EnumValue *>(node)) {
            return type_check(enumValue, context);
        }
        if (const auto methodCall = dynamic_cast<ast::MethodCallNode *>(node)) {
            return type_check(methodCall, context);
        }
        if (const auto arrayRepeatInit = dynamic_cast<ast::ArrayRepeatInitializer *>(node)) {
            return type_check(arrayRepeatInit, context);
        }
        if (const auto deferStmt = dynamic_cast<ast::DeferStatement *>(node)) {
            return type_check(deferStmt, context);
        }
        if (const auto typeDef = dynamic_cast<ast::TypeDefinition *>(node)) {
            return type_check_typedef(typeDef, context);
        }

        if (const auto derefNode = dynamic_cast<ast::DerefNode *>(node)) {
            return type_check_deref(derefNode, context);
        }

        if (const auto lambdaExpr = dynamic_cast<ast::LambdaExpression *>(node)) {
            return type_check_lambda(lambdaExpr, context);
        }

        if (const auto interpolatedString = dynamic_cast<ast::InterpolatedString *>(node)) {
            return type_check(interpolatedString, context);
        }
        if (const auto destructureStruct = dynamic_cast<ast::DestructureStruct *>(node)) {
            return type_check(destructureStruct, context);
        }
        if (const auto destructureTuple = dynamic_cast<ast::DestructureTuple *>(node)) {
            return type_check(destructureTuple, context);
        }
        if (const auto binaryAssign = dynamic_cast<ast::BinaryAssignmentExpression *>(node)) {
            return type_check_binary_assign(binaryAssign, context);
        }

        DBG_ASSERT(node != nullptr, "Node is null");

        context.messages.insert({
            parser::OutputType::ERROR,
            node->expressionToken(),
            "Unknown AST node that cannot be type checked yet."
        });
    }

    void type_check(ast::DestructureStruct *node, Context &context) {
        const auto type = context.currentScope->getTypeByName(node->variantName().lexical());
        if (!type) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->variantName(),
                "Unknown variant type '" + node->variantName().lexical() + "'."
            });
            return;
        }
        node->setExpressionType(type.value());
        const auto unionType = std::dynamic_pointer_cast<types::UnionType>(type.value());
        const auto variant = unionType->getVariant(node->expressionToken().lexical());
        if (!variant) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Unknown variant '" + node->expressionToken().lexical() + "' in union type '" +
                node->variantName().lexical() + "'."
            });
            return;
        }
        if (variant.value().type != types::UnionVariantType::STRUCT) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Variant '" + node->expressionToken().lexical() + "' in union type '" +
                node->variantName().lexical() + "' is not a struct."
            });
            return;
        }
        auto fields = variant.value().fields;
        for (const auto &memberName: node->memberNames()) {
            auto field = std::ranges::find_if(fields, [&](const types::StructField &field) {
                return field.name == memberName.lexical();
            });
            if (field == fields.end()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    memberName,
                    "Unknown field '" + memberName.lexical() + "' in variant type '" +
                    variant.value().name + "'."
                });
            } else {
                auto variable = Variable{
                    .nameToken = memberName,
                    .type = field->type,

                };
                context.currentScope->addVariable(memberName.lexical(), variable);
            }
        }
    }

    void type_check_binary_assign(ast::BinaryAssignmentExpression *node, Context &context) {
        const auto lhs = node->lhs().value();
        type_check_base(lhs, context);
        type_check_base(node->rhs(), context);

        if (lhs->expressionType() && node->rhs()->expressionType()) {
            if (lhs->expressionType().value() != node->rhs()->expressionType().value()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Type mismatch in binary assignment: LHS is of type '" +
                               lhs->expressionType().value()->name() + "' but RHS is of type '" +
                               node->rhs()->expressionType().value()->name() + "'."
                });
            } else {
                node->setExpressionType(lhs->expressionType().value());
            }
        }
        // check mutability
        if (lhs->constant()) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Cannot assign to constant variable."
            });
        }
    }


    void type_check(ast::DestructureTuple *node, Context &context) {
        const auto type = context.currentScope->getTypeByName(node->variantName().lexical());
        if (!type) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->variantName(),
                "Unknown variant type '" + node->variantName().lexical() + "'."
            });
            return;
        }

        auto unionType = std::dynamic_pointer_cast<types::UnionType>(type.value());
        if (unionType->isGeneric()) {
            if (auto accessNode = node->accessNode()) {
                auto tmp = accessNode;
                auto accessType = accessNode->expressionType().value();
                if (auto refAccess = std::dynamic_pointer_cast<types::ReferenceType>(accessType)) {
                    accessType = refAccess->baseType();
                }

                if (accessType->rawTypeName() == unionType->
                    rawTypeName()) {
                    unionType = std::dynamic_pointer_cast<UnionType>(accessType);
                    node->setExpressionType(accessType);
                } else {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "The type of the access node '" + accessType->rawTypeName() +
                        "' does not match the type '" +
                        unionType->rawTypeName() + "' of the destructured tuple."
                    });
                }
            } else {
                const auto matchingTypes = context.currentFunction->matchingTypes(unionType->rawTypeName());
                if (matchingTypes.size() > 0) {
                    node->setExpressionType(matchingTypes.at(0));
                    unionType = std::dynamic_pointer_cast<UnionType>(matchingTypes.at(0));
                }
            }
        } else {
            node->setExpressionType(unionType);
        }

        const auto variant = unionType->getVariant(node->expressionToken().lexical());
        if (!variant) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Unknown variant '" + node->expressionToken().lexical() + "' in union type '" +
                node->variantName().lexical() + "'."
            });
            return;
        }
        if (variant.value().type != types::UnionVariantType::TUPLE) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Variant '" + node->expressionToken().lexical() + "' in union type '" +
                node->variantName().lexical() + "' is not a tuple."
            });
            return;
        }
        const auto fields = variant.value().associatedTypes;
        for (size_t i = 0; i < node->memberNames().size(); ++i) {
            if (i >= fields.size()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->memberNames()[i],
                    "Too many members in destructure of variant '" + variant.value().name + "'."
                });
                break;
            }
            auto variable = Variable{
                .nameToken = node->memberNames()[i],
                .type = fields[i],
            };
            context.currentScope->addVariable(node->memberNames()[i].lexical(), variable);
        }
    }

    void type_check(ast::InterpolatedString *node, Context &context) {
        for (auto &part: node->nodes()) {
            type_check_base(part.get(), context);
        }
        type_check_base(node->accessNode().get(), context);
        if (const auto type = node->accessNode()->expressionType()) {
            node->setExpressionType(type.value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine type of interpolated string expression."
            });
        }
    }

    void type_check_deref(ast::DerefNode *node, Context &context) {
        type_check_base(node->accessNode(), context);
        if (node->accessNode()->expressionType()) {
            const auto accessType = node->accessNode()->expressionType().value();
            node->setExpressionType(context.currentScope->getPointerType(accessType).value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine type of dereference operand."
            });
        }
    }

    void type_check_funcsig(ast::FunctionSignature *node, Context &context) {
        if (node->expressionType().has_value())
            return;


        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);
        for (auto &arg: node->args()) {
            if (!arg.rawType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Missing type for argument '" + arg.name.lexical() + "'."
                });
                continue;
            }
            arg.type = resolveFromRawType(arg.rawType.value().get(), context.currentScope);

            if (!arg.type) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + arg.rawType.value()->fullTypeName() + "' for argument '" + arg.name.lexical()
                    +
                    "'."
                });
            }
        }

        for (auto &raw: node->rawAnnotations()) {
            if (const auto annotationType = resolveAnnotation(raw.get(), context)) {
                node->addAnnotation(annotationType);
            }
        }
        if (node->returnType()) {
            if (const auto returnType = resolveFromRawType(node->returnType().value(), context.currentScope)) {
                node->setExpressionType(returnType.value());
                node->setResolvedReturnType(returnType.value());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + node->returnType().value()->fullTypeName() + "' for the function return."
                });
            }
        } else {
            node->setExpressionType(context.currentScope->getTypeByName("void").value());
            node->setResolvedReturnType(context.currentScope->getTypeByName("void").value());
        }

        context.endScope();
    }


    void type_check(ast::DeferStatement *node, Context &context) {
        type_check_base(node->deferredNode(), context);
    }

    void type_check(ast::BlockNode *node, Context &context) {
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);
        for (auto &stmt: node->statements()) {
            type_check_base(stmt.get(), context);
        }
        context.endScope();
        if (!node->statements().empty() && node->statements().back()->expressionType()) {
            node->setExpressionType(node->statements().back()->expressionType().value());
        }
    }

    void type_check(ast::MethodCallNode *node, Context &context) {
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);
        type_check_base(node->instanceNode(), context);
        for (auto &arg: node->args()) {
            type_check_base(arg.get(), context);
        }

        if (!node->instanceNode()->expressionType()) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine type of method call instance."
            });
            return;
        }

        const auto methodName = node->functionName();
        const ast::FunctionDefinitionBase *matchedMethod = nullptr;

        auto instanceType = node->instanceNode()->expressionType().value();
        if (const auto refAccess = dynamic_cast<ast::ReferenceAccess *>(node->instanceNode())) {
            if (refAccess->expressionType()) {
                if (const auto ptrType = std::dynamic_pointer_cast<
                    types::ReferenceType>(refAccess->expressionType().value())) {
                    instanceType = ptrType->baseType();
                }
            }
        } else if (const auto refType = std::dynamic_pointer_cast<types::ReferenceType>(instanceType)) {
            instanceType = refType->baseType();
        }


        if (const auto typeWithMethods = std::dynamic_pointer_cast<types::VariableTypeWithMethods>(instanceType)) {
            const auto &methods = typeWithMethods->methods();
            auto filteredMethods = methods | std::ranges::views::filter([methodName](auto &method) {
                return method->functionName() == methodName;
            });
            if (filteredMethods.empty()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Type '" + instanceType->name() + "' does not have a method named '" + methodName + "'."
                });
                context.endScope();
                return;
            }


            for (const auto &method: filteredMethods) {
                if (method->args().size() - 1 != node->args().size()) {
                    continue;
                }
                context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

                type_check_base(method.get(), context);
                context.endScope();

                bool allParamsMatch = true;
                for (size_t i = 1; i < method->args().size(); ++i) {
                    if (!method->args()[i].type) {
                        allParamsMatch = false;
                        break;
                    }
                    if (node->args()[i - 1]->expressionType() == nullptr || !node->args()[i - 1]->expressionType()
                        ||
                        node->args()[i - 1]->expressionType().value()->name() !=
                        method->args()[i].type.value()->name()) {
                        allParamsMatch = false;
                        break;
                    }
                }
                auto selfArg = method->args()[0];
                if (!selfArg.isConstant) {
                    if (node->instanceNode()->constant()) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Mutability mismatch for 'self' argument in method '" + node->functionName() +
                            "': expected 'mutable', but got 'immutable'."
                        });
                    }
                }

                if (allParamsMatch) {
                    for (size_t i = 1; i < method->args().size(); ++i) {
                        const auto &arg = method->args()[i];
                        const auto &argNode = node->args()[i - 1];
                        if (!arg.isConstant && argNode->constant()) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                argNode->expressionToken(),
                                "Mutability mismatch for argument " + arg.name.lexical() + " in method '" +
                                node->functionName() + "': expected '" +
                                (arg.isConstant ? "immutable" : "mutable") + "', but got '" +
                                (argNode->constant() ? "immutable" : "mutable") + "'."
                            });
                        }
                    }


                    if (method->visibilityModifier() == ast::VisibilityModifier::PRIVATE and context.currentFunction
                        and
                        (!context.currentFunction->isMethod() or
                         context.currentFunction->parentStruct().value()->name() != typeWithMethods->name())
                    ) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Method '" + methodName + "' is private and cannot be accessed from this module."
                        });
                        context.currentScope = context.currentScope->parentScope();
                        return;
                    }


                    matchedMethod = method.get();
                    break;
                }
            }
        } else if (const auto interFaceType = std::dynamic_pointer_cast<types::InterfaceType>(instanceType)) {
            const auto &methods = interFaceType->methods();
            auto filteredMethods = methods | std::ranges::views::filter([methodName](auto &method) {
                return method->functionName() == methodName;
            });
            if (filteredMethods.empty()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Type '" + instanceType->name() + "' does not have a method named '" + methodName + "'."
                });
                context.currentScope = context.currentScope->parentScope();
                return;
            }


            for (const auto &method: filteredMethods) {
                if (method->args().size() - 1 != node->args().size()) {
                    continue;
                }
                context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

                type_check_base(method.get(), context);
                context.currentScope = context.currentScope->parentScope();

                bool allParamsMatch = true;
                for (size_t i = 1; i < method->args().size(); ++i) {
                    if (!method->args()[i].type) {
                        allParamsMatch = false;
                        break;
                    }
                    if (node->args()[i - 1]->expressionType() == nullptr || !node->args()[i - 1]->expressionType()
                        ||
                        node->args()[i - 1]->expressionType().value()->name() !=
                        method->args()[i].type.value()->name()) {
                        allParamsMatch = false;
                        break;
                    }
                }
                auto selfArg = method->args()[0];
                if (!selfArg.isConstant) {
                    if (node->instanceNode()->constant()) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Mutability mismatch for 'self' argument in method '" + node->functionName() +
                            "': expected 'mutable', but got 'immutable'."
                        });
                    }
                }

                if (allParamsMatch) {
                    for (size_t i = 1; i < method->args().size(); ++i) {
                        const auto &arg = method->args()[i];
                        const auto &argNode = node->args()[i - 1];
                        if (!arg.isConstant && argNode->constant()) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                argNode->expressionToken(),
                                "Mutability mismatch for argument " + arg.name.lexical() + " in method '" +
                                node->functionName() + "': expected '" +
                                (arg.isConstant ? "immutable" : "mutable") + "', but got '" +
                                (argNode->constant() ? "immutable" : "mutable") + "'."
                            });
                        }
                    }


                    if (method->visibilityModifier() == ast::VisibilityModifier::PRIVATE and context.currentFunction
                        and
                        (!context.currentFunction->isMethod() or
                         context.currentFunction->parentStruct().value()->name() != interFaceType->name())
                    ) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Method '" + methodName + "' is private and cannot be accessed from this module."
                        });
                        context.currentScope = context.currentScope->parentScope();
                        return;
                    }


                    matchedMethod = method.get();
                    break;
                }
            }
        } else if (auto arrayType = std::dynamic_pointer_cast<types::ArrayType>(instanceType)) {
            // OK
            if (methodName == "length" && node->args().empty()) {
                node->setExpressionType(context.currentScope->getTypeByName("i32").value());
                return;
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Array type does not have a method named '" + methodName + "'."
                });
                context.currentScope = context.currentScope->parentScope();
                return;
            }
        } else if (auto enumType = std::dynamic_pointer_cast<types::EnumType>(instanceType)) {
            // OK
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Type '" + instanceType->name() + "' does not support method calls."
            });
            context.endScope();
            return;
        }


        if (!matchedMethod) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "No matching overload found for method '" + methodName +
                           "' with the given argument types for the signature '" + node->functionSignature() + "'."
            });
            return;
        }
        if (matchedMethod->expressionType())
            node->setExpressionType(matchedMethod->expressionType().value());
        context.endScope();
        context.currentScope->increaseFunctionUsage(node->functionSignature());
    }

    void type_check(ast::EnumValue *node, Context &context) {
        if (const auto type = context.currentScope->getTypeByName(node->expressionToken().lexical())) {
            if (const auto enumType = std::dynamic_pointer_cast<types::EnumType>(
                type.value())) {
                const auto variantIt = std::ranges::find_if(enumType->variants(),
                                                            [&](const types::EnumVariant &variant) {
                                                                return variant.name == node->variantName().
                                                                       lexical();
                                                            });
                if (variantIt == enumType->variants().end()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Enum '" + enumType->name() + "' does not have a variant named '" +
                        node->variantName().lexical() + "'."
                    });
                    return;
                }
                node->setExpressionType(type.value());
            } else if (const auto unionType = std::dynamic_pointer_cast<types::UnionType>(type.value())) {
                const auto variantIt = std::ranges::find_if(unionType->variants(),
                                                            [&](const types::UnionVariant &variant) {
                                                                return variant.name == node->variantName().
                                                                       lexical();
                                                            });
                if (variantIt == unionType->variants().end()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Union '" + unionType->name() + "' does not have a variant named '" +
                        node->variantName().lexical() + "'."
                    });
                    return;
                }
                if (unionType->isGeneric()) {
                    if (const auto accessNode = node->accessNode()) {
                        auto accessType = accessNode->expressionType().value();
                        if (const auto refAccess = std::dynamic_pointer_cast<types::ReferenceType>(accessType)) {
                            accessType = refAccess->baseType();
                        }

                        if (accessType->rawTypeName() == unionType->
                            rawTypeName()) {
                            node->setExpressionType(accessType);
                        } else {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                node->expressionToken(),
                                "The type of the access node '" + accessType->rawTypeName() +
                                "' does not match the type '" +
                                unionType->rawTypeName() + "' of the enum access."
                            });
                        }
                    } else {
                        const auto matchingTypes = context.currentFunction->matchingTypes(unionType->rawTypeName());
                        if (matchingTypes.size() > 0) {
                            node->setExpressionType(matchingTypes.at(0));
                        }
                    }
                } else {
                    node->setExpressionType(unionType);
                }
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Attempting to access enum variant on a non-enum type '" +
                    node->variantName().lexical() + "'."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type of enum access for the name '" + node->expressionToken().lexical()
                           + "'"
            });
        }
    }

    void type_check(ast::EnumAccess *node, Context &context) {
        if (const auto type = context.currentScope->getTypeByName(node->expressionToken().lexical())) {
            if (const auto enumType = std::dynamic_pointer_cast<types::EnumType>(
                type.value())) {
                const auto variantIt = std::ranges::find_if(enumType->variants(),
                                                            [&](const types::EnumVariant &variant) {
                                                                return variant.name == node->variantName().
                                                                       lexical();
                                                            });
                if (variantIt == enumType->variants().end()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Enum '" + enumType->name() + "' does not have a variant named '" +
                        node->variantName().lexical() + "'."
                    });
                    return;
                }
                node->setExpressionType(type.value());
            } else if (const auto unionType = std::dynamic_pointer_cast<types::UnionType>(type.value())) {
                const auto variantIt = std::ranges::find_if(unionType->variants(),
                                                            [&](const types::UnionVariant &variant) {
                                                                return variant.name == node->variantName().
                                                                       lexical();
                                                            });
                if (variantIt == unionType->variants().end()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Union '" + unionType->name() + "' does not have a variant named '" +
                        node->variantName().lexical() + "'."
                    });
                    return;
                }
                if (unionType->isGeneric()) {
                    const auto matchingTypes = context.currentFunction->matchingTypes(unionType->rawTypeName());
                    if (!matchingTypes.empty()) {
                        for (const auto &foundType: matchingTypes) {
                            if (!foundType->isGeneric()) {
                                node->setExpressionType(foundType);
                            }
                        }
                        if (!node->expressionType()) {
                            node->setExpressionType(matchingTypes.at(0));
                        }
                    } else {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Union '" + unionType->rawTypeName() + "' was not defined in the scope."
                        });
                    }
                } else {
                    node->setExpressionType(unionType);
                }
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Attempting to access enum variant on a non-enum type '" +
                    node->variantName().lexical() + "'."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type of enum access for the name '" + node->expressionToken().lexical()
                           + "'"
            });
        }
    }

    void type_check(ast::RangeExpression *node, Context &context) {
        type_check_base(node->start(), context);
        type_check_base(node->end(), context);
        if (node->start()->expressionType() && node->end()->expressionType()) {
            if (node->start()->expressionType().value()->name() !=
                node->end()->expressionType().value()->name()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Type mismatch in range expression: start is of type '" +
                    node->start()->expressionType().value()->name() +
                    "', but end is of type '" + node->end()->expressionType().value()->name() + "'."
                });
                return;
            }

            node->setExpressionType(node->start()->expressionType().value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine types in range expression."
            });
            return;
        }
    }

    bool check_case_matching(const EnumVariant &variant, const std::vector<ast::MatchCase> &match_cases) {
        for (const auto &[caseKeys, _]: match_cases) {
            if (std::ranges::any_of(caseKeys, [&](const auto &key) {
                if (const auto &enumAccess = std::dynamic_pointer_cast<ast::EnumValue>(key)) {
                    return enumAccess->variantName().lexical() == variant.name;
                }
                return false;
            })) {
                return true;
            }
        }
        return false;
    }

    void type_check(ast::MatchExpression *node, Context &context) {
        type_check_base(node->accessNode(), context);
        bool isExhaustive = false;
        std::optional<std::shared_ptr<types::VariableType> > accessType = node->accessNode()->expressionType();
        if (accessType) {
            if (auto refType = std::dynamic_pointer_cast<types::ReferenceType>(accessType.value())) {
                accessType = refType->baseType();
            }
        }

        for (auto &[matchKeys, expression]: node->matchCases()) {
            for (auto &key: matchKeys) {
                if (const auto destructureStructNode = std::dynamic_pointer_cast<ast::DestructureStruct>(key)) {
                    destructureStructNode->setAccessNode(node->accessNode());
                } else if (const auto destructureTupleNode = std::dynamic_pointer_cast<ast::DestructureTuple>(key)) {
                    destructureTupleNode->setAccessNode(node->accessNode());
                } else if (const auto enumValue = std::dynamic_pointer_cast<ast::EnumValue>(key)) {
                    enumValue->setAccessNode(node->accessNode());
                }
                type_check_base(key.get(), context);
                if (key->expressionToken().lexical() == "_") {
                    isExhaustive = true;
                }
                if (!key->expressionType() && key->expressionToken().lexical() != "_") {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        key->expressionToken(),
                        "Could not determine the type of the match key!"
                    });
                } else if (key->expressionType() && *key->expressionType().value() != *accessType.value() and
                           key->expressionToken().lexical() != "_"
                ) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        key->expressionToken(),
                        "The case element has the type " + key->expressionType().value()->name() +
                        " that does not match the type " + accessType.value()->name() + "!"
                    });
                }
            }
            type_check_base(expression.get(), context);
            if (expression->expressionType()) {
                node->setExpressionType(expression->expressionType().value());
            }
        }
        if (accessType && !isExhaustive) {
            if (const auto enumType = std::dynamic_pointer_cast<types::EnumType>(
                accessType.value())) {
                for (const auto &variant: enumType->variants()) {
                    if (!check_case_matching(variant, node->matchCases())) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Non-exhaustive match expression: missing case for variant '" + variant.name + "'."
                        });
                    }
                }
            }
        }
        if (!node->expressionType()) {
            node->setExpressionType(context.typeRegistry.getTypeByName("void", false).value());
        }
    }

    void type_check(ast::ReferenceAccess *node, Context &context) {
        type_check_base(node->accessNode(), context);
        if (node->accessNode()->expressionType()) {
            if (auto refType = std::dynamic_pointer_cast<types::ReferenceType>(
                node->accessNode()->expressionType().value())) {
                node->setExpressionType(node->accessNode()->expressionType().value());
                return;
            }
            node->setExpressionType(
                context.currentScope->getReferenceType(node->accessNode()->expressionType().value()).value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine type of reference access base."
            });
        }
    }

    void type_check_field_assign(ast::FieldAssignment *node, Context &context) {
        type_check_base(node->expression(), context);
        type_check_base(node->accessNode(), context);
        if (node->accessNode()->expressionType() && node->expression()->expressionType()) {
            if (*node->accessNode()->expressionType().value() != *node->expression()->expressionType().value()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Type mismatch in field assignment: field '" + node->accessNode()->expressionToken().
                    lexical() +
                    "' is of type '" + node->accessNode()->expressionType().value()->name() +
                    "', but assigned expression is of type '" + node->expression()->expressionType().value()->name()
                    +
                    "'."
                });
                return;
            }
            if (const auto accessNode = dynamic_cast<ast::FieldAccess *>(node->accessNode())) {
                node->setStructType(accessNode->structType().value());
            }

            node->setExpressionType(node->expression()->expressionType().value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Could not determine types in field assignment."
            });
            return;
        }

        if (node->accessNode()->constant()) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "cannot modify a field of an immutable variable."
            });
            return;
        }
    }

    void type_check_field_access(ast::FieldAccess *node, Context &context) {
        type_check_base(node->accessNode(), context);
        if (node->accessNode()) {
            if (const auto varAccess = dynamic_cast<ast::VariableAccess *>(node->accessNode())) {
                if (!varAccess->expressionType()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Could not determine type of variable '" + varAccess->expressionToken().lexical() +
                        "' in field access."
                    });
                    return;
                }
                std::shared_ptr<types::StructType> structType = nullptr;
                if (const auto referenceType = std::dynamic_pointer_cast<
                    types::ReferenceType>(varAccess->expressionType().value())) {
                    if (const auto _structType = std::dynamic_pointer_cast<
                        types::StructType>(referenceType->baseType())) {
                        structType = _structType;
                    }
                } else if (const auto _structType = std::dynamic_pointer_cast<
                    types::StructType>(varAccess->expressionType().value())) {
                    structType = _structType;
                }
                if (structType) {
                    const auto fieldIt = std::ranges::find_if(structType->fields(),
                                                              [&](const types::StructField &field) {
                                                                  return field.name == node->fieldName().lexical();
                                                              });
                    if (fieldIt == structType->fields().end()) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Field '" + node->fieldName().lexical() + "' does not exist in struct type '" +
                            structType->name() + "'."
                        });
                        return;
                    }
                    if (context.currentFunction && context.currentFunction->isMethod() && context.currentFunction->
                        parentStruct() &&
                        context.currentFunction->parentStruct().value()->name() == structType->name() &&
                        fieldIt->visibilityModifier == ast::VisibilityModifier::PRIVATE) {
                        // OK, accessing private field from within the same struct
                    } else if (fieldIt->visibilityModifier == ast::VisibilityModifier::PRIVATE) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Field '" + node->fieldName().lexical() +
                            "' is private and cannot be accessed from this module."
                        });
                        return;
                    }
                    node->setExpressionType(fieldIt->type);
                    node->setStructType(varAccess->expressionType().value());
                } else {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Type '" + varAccess->expressionType().value()->name() +
                        "' is not a struct type, cannot access field '" + node->fieldName().lexical() + "'."
                    });
                    return;
                }
            } else if (const auto fieldAccess = dynamic_cast<ast::FieldAccess *>(node->accessNode())) {
                if (!fieldAccess->expressionType()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Could not determine type of field '" + fieldAccess->fieldName().lexical() +
                        "' in nested field access."
                    });
                    return;
                }
                if (const auto structType = std::dynamic_pointer_cast<types::StructType>(
                    fieldAccess->expressionType().value())) {
                    const auto fieldIt = std::ranges::find_if(structType->fields(),
                                                              [&](const types::StructField &field) {
                                                                  return field.name == node->fieldName().lexical();
                                                              });
                    if (fieldIt == structType->fields().end()) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Field '" + node->fieldName().lexical() + "' does not exist in struct type '" +
                            structType->name() + "'."
                        });
                        return;
                    }
                    node->setExpressionType(fieldIt->type);
                    node->setStructType(fieldAccess->expressionType().value());
                }
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Field access base is not a variable or field access."
                });
                return;
            }
        }
        DBG_ASSERT(node->structType(), "Struct type is null in field access");
    }

    static void type_check_field(const ast::StructInitField &field, const std::vector<StructField> &structFields,
                                 Context &context) {
        type_check_base(field.value.get(), context);
        for (auto &sourceField: structFields) {
            if (sourceField.name == field.name.lexical()) {
                if (!field.value->expressionType()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        field.value->expressionToken(),
                        "Could not determine type of expression for field '" + field.name.lexical() + "'."
                    });
                    return;
                }
                if (*field.value->expressionType().value() != *sourceField.type) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        field.value->expressionToken(),
                        "Type mismatch for field '" + field.name.lexical() + "': expected '" +
                        sourceField.type->name() + "', but got '" +
                        field.value->expressionType().value()->name() + "'."
                    });
                }
                return;
            }
        }
        context.messages.insert({
            .outputType = parser::OutputType::ERROR,
            .token = field.name,
            .message = "Field '" + field.name.lexical() + "' does not exist in the struct."
        });
    }

    void type_check(ast::StructInitialization *node, Context &context) {
        if (const auto unionName = node->unionName()) {
            const auto unionType = context.currentScope->getTypeByName(unionName.value().lexical());
            if (!unionType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    unionName.value(),
                    "Union type not found."
                });
                return;
            }
            if (const auto structType = std::dynamic_pointer_cast<types::UnionType>(unionType.value())) {
                const auto variant = structType->getVariant(node->structName());
                for (auto &field: node->fields()) {
                    type_check_field(field, variant->fields, context);
                }
                node->setExpressionType(unionType.value());

                if (!variant) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "The variant " + node->structName() +
                                   " is not a valid variant type."
                    });
                }
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->unionName().value(),
                    .message = "The type " + node->unionName().value().lexical() +
                               " is not a valid union type."
                });
            }
        } else if (const auto type = types::resolveFromRawType(node->rawType().get(), context.currentScope, true)) {
            if (const auto structType = std::dynamic_pointer_cast<types::StructType>(type.value())) {
                for (auto &field: node->fields()) {
                    type_check_field(field, structType->fields(), context);
                }
                node->setExpressionType(type.value());
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "The type " + node->structName() +
                               " is not a valid structure type."
                });
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type " + node->structName() +
                           " for the structure initialization."
            });
        }
    }

    void type_check(ast::TypeCast *node, Context &context) {
        const auto type = resolveFromRawType(node->rawType(), context.currentScope);
        if (!type) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->rawType()->typeToken,
                "Unknown type '" + node->rawType()->fullTypeName() + "' in type cast."
            });
            return;
        }
        node->setExpressionType(type.value());
        type_check_base(node->value(), context);
        if (!node->value()->expressionType()) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->value()->expressionToken(),
                .message = "Could not determine type of expression in type cast."
            });
            return;
        }
    }

    void type_check(ast::LogicalExpression *node, Context &context) {
        if (node->lhs())
            type_check_base(node->lhs(), context);
        if (node->rhs())
            type_check_base(node->rhs(), context);
        if (node->lhs() && node->lhs()->expressionType() && node->rhs() && node->rhs()->expressionType()) {
            if (node->lhs()->expressionType().value()->name() != "bool" ||
                node->rhs()->expressionType().value()->name() != "bool") {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Logical expressions require boolean operands, but got '" +
                               node->lhs()->expressionType().value()->name() + "' and '" +
                               node->rhs()->expressionType().value()->name() + "'."
                });
                return;
            }
            node->setExpressionType(context.currentScope->getTypeByName("bool").value());
        } else if (node->rhs()->expressionType() && node->logical_operator() == ast::LogicalOperator::NOT) {
            node->setExpressionType(context.currentScope->getTypeByName("bool").value());
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine types of operands in logical expression."
            });
        }
    }


    static bool type_check_iterator_loop(ast::ForLoop *node, Context &context) {
        const auto varType = node->range()->expressionType();
        if (!varType) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type of the for loop range expression."
            });
            return true;
        }
        if (const auto arrayType = dynamic_cast<ArrayType *>(varType.value().get())) {
            node->setExpressionType(arrayType->baseType());
            context.currentScope->addVariable(node->iteratorToken().lexical(), Variable{
                                                  .nameToken = node->iteratorToken(),
                                                  .type = arrayType->baseType(),
                                                  .constant = false

                                              });
        } else if (const auto sliceType = dynamic_cast<SliceType *>(varType.value().get())) {
            node->setExpressionType(sliceType->baseType());
            context.currentScope->addVariable(node->iteratorToken().lexical(), Variable{
                                                  node->iteratorToken(), sliceType->baseType(),
                                                  false
                                              });
        } else {
            node->setExpressionType(varType.value());
            context.currentScope->addVariable(node->iteratorToken().lexical(), Variable{
                                                  node->iteratorToken(), varType.value(),
                                                  false
                                              });
        }

        return false;
    }

    void type_check(ast::ForLoop *node, Context &context) {
        type_check_base(node->range(), context);
        if (type_check_iterator_loop(node, context)) return;
        // Create a new scope for the loop variable

        type_check_base(node->block(), context);
    }

    void type_check(const ast::WhileLoop *node, Context &context) {
        type_check_base(node->condition(), context);
        type_check_base(node->block(), context);
    }

    void type_check(ast::IfCondition *node, Context &context) {
        type_check_base(node->condition(), context);
        type_check_base(node->ifBlock(), context);
        if (const auto elseBlock = node->elseBlock()) {
            type_check_base(elseBlock.value(), context);
        }
    }

    static bool typecheckOperatorMethod(ast::OperatorNode *node, Context &context) {
        std::optional<std::shared_ptr<types::StructType> > lhsStructType = std::nullopt;
        if (node->lhs()) {
            if (const auto lhsType = node->lhs().value()->expressionType()) {
                if (auto structType = std::dynamic_pointer_cast<types::StructType>(
                    lhsType.value())) {
                    lhsStructType = structType;
                    auto lhsToken = node->lhs().value()->expressionToken();
                    node->setLhs(std::make_unique<ast::ReferenceAccess>(
                        lhsToken,
                        std::move(node->movelhs())
                    ));
                    type_check_base(node->lhs().value(), context);
                }
            }
        }


        if (lhsStructType) {
            const auto &methods = lhsStructType.value()->methods();
            const auto operatorMethodIt = std::ranges::find_if(methods, [&](const auto &method) {
                return method->functionName() == node->operatorFunctionName() &&
                       method->args().size() == 2 &&
                       method->args()[0].type &&
                       method->args()[0].type.value()->name() ==
                       node->lhs().value()->expressionType().value()->name() &&
                       method->args()[1].type &&
                       method->args()[1].type.value()->name() ==
                       node->rhs()->expressionType().value()->name();
            });
            // filter by parameter types

            if (operatorMethodIt != methods.end()) {
                type_check_funcdef(operatorMethodIt->get(), context);
                if (operatorMethodIt->get()->visibilityModifier() != ast::VisibilityModifier::PUBLIC) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = operatorMethodIt->get()->expressionToken(),
                        .message = "The method '" + operatorMethodIt->get()->functionSignature() +
                                   "' must be public to be used as an operator."
                    });
                }
                if (operatorMethodIt->get()->expressionType()) {
                    node->setOperatorFunction(operatorMethodIt->get());
                    node->setExpressionType(operatorMethodIt->get()->expressionType().value());
                    context.currentScope->increaseFunctionUsage((*operatorMethodIt)->functionSignature());
                    return true;
                }
            } else {
                const auto &functions = context.findFunctionsByName("", node->operatorFunctionName(), false);
                const auto operatorFunctionIt = std::ranges::find_if(functions, [&](const auto &method) {
                    return method->args().size() == 2 &&
                           method->args()[0].type &&
                           method->args()[0].type.value()->name() ==
                           node->lhs().value()->expressionType().value()->name() &&
                           method->args()[1].type &&
                           method->args()[1].type.value()->name() ==
                           node->rhs()->expressionType().value()->name();
                });

                if (operatorFunctionIt != functions.end()) {
                    type_check_base(*operatorFunctionIt, context);
                    if ((*operatorFunctionIt)->expressionType()) {
                        node->setOperatorFunction(*operatorFunctionIt);
                        node->setExpressionType((*operatorFunctionIt)->expressionType().value());
                        context.currentScope->increaseFunctionUsage((*operatorFunctionIt)->functionSignature());

                        return true;
                    }
                } else {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Operator '" + node->operatorFunctionName() + "' is not overloaded for struct type '"
                                   +
                                   lhsStructType.value()->name() + "'."
                    });
                    return true;
                }
            }
        }
        return false;
    }

    void type_check(ast::Comparison *node, Context &context) {
        type_check_base(node->lhs().value(), context);
        type_check_base(node->rhs(), context);
        if (typecheckOperatorMethod(node, context)) return;

        const auto lhs = node->lhs().value();
        const auto rhs = node->rhs();
        if (lhs->expressionType() && rhs->expressionType()) {
            if (*lhs->expressionType().value() != *rhs->expressionType().value()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Type mismatch in comparison: left is of type '" +
                               lhs->expressionType().value()->name() + "', right is of type '" +
                               rhs->expressionType().value()->name() + "'."
                });
                return;
            }
            node->setExpressionType(context.currentScope->getTypeByName("bool").value());
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine types of operands in comparison."
            });
        }
    }

    void type_check(ast::ArrayRepeatInitializer *node, Context &context) {
        type_check_base(node->value(), context);
        type_check_base(node->count(), context);
        if (!node->value()->expressionType()) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type of array value."
            });
            return;
        }
        if (node->count()->expressionType()) {
            if (node->count()->expressionType().value()->name() != "i32") {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Array repeat count must be of type 'i32', but got '" +
                               node->count()->expressionType().value()->name() + "'."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine type of array repeat count."
            });
            return;
        }
        size_t countValue = 0;
        if (const auto numberConst = dynamic_cast<ast::NumberConstant *>(node->count())) {
            if (numberConst->numberType() == ast::NumberType::INTEGER) {
                countValue = std::get<int64_t>(numberConst->value());
            }
        }
        node->setExpressionType(
            context.currentScope->getArrayType(node->value()->expressionType().value(),
                                               countValue).value());
    }

    void type_check(ast::ArrayInitializer *node, Context &context) {
        auto elementType = std::shared_ptr<VariableType>(nullptr);
        for (auto &element: node->elements()) {
            if (elementType == nullptr) {
                type_check_base(element.get(), context);
                if (element->expressionType()) {
                    elementType = element->expressionType().value();
                } else {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Could not determine type of array element."
                    });
                    return;
                }
            } else {
                type_check_base(element.get(), context);
                if (element->expressionType()) {
                    if (element->expressionType().value()->name() != elementType->name()) {
                        context.messages.insert({
                            .outputType = parser::OutputType::ERROR,
                            .token = node->expressionToken(),
                            .message = "Type mismatch in array initializer: expected element of type '" +
                                       elementType->name() + "', but got '" + element->expressionType().value()->name()
                                       + "'."
                        });
                        return;
                    }
                    node->setExpressionType(
                        context.currentScope->getArrayType(element->expressionType().value(),
                                                           node->elements().size()).
                        value());
                } else {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Could not determine type of array element."
                    });
                    return;
                }
            }
        }
        if (node->elements().empty()) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Array initializer cannot be empty."
            });
            return;
        }
    }

    void type_check(ast::ArrayAssignment *node, Context &context) {
        type_check_base(node->accessNode(), context);
        type_check_base(node->value(), context);
        type_check_base(node->index(), context);
        const auto varType = node->accessNode()->expressionType();
        if (!varType) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Type of the array access expression could not be determined."
            });
            return;
        }
        if (node->accessNode()->constant()) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Cannot assign to an element of an immutable array."
            });
            return;
        }

        node->setArrayType(varType.value());
        if (const auto arrayType = dynamic_cast<ArrayType *>(varType.value().get())) {
            node->setExpressionType(arrayType->baseType());
        } else if (const auto pointerType = dynamic_cast<PointerType *>(varType.value().get())) {
            node->setExpressionType(pointerType->baseType());
        } else if (const auto sliceType = dynamic_cast<types::SliceType *>(varType.value().get())) {
            const auto dataField = sliceType->field("data");
            if (!dataField) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Internal error: slice type does not have a 'data' field."
                });
                return;
            }
            if (const auto dataPtr = std::dynamic_pointer_cast<types::PointerType>(dataField->type)) {
                node->setExpressionType(dataPtr->baseType());
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Internal error: 'data' field of slice type is not a pointer type."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Type '" + varType.value()->name() + "' is not an array, slice or pointer type."
            });
            return;
        }
        if (node->expressionType() && node->value()->expressionType()) {
            if (node->expressionType().value()->name() != node->value()->expressionType().value()->name()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Type mismatch in array assignment: array element is of type '" +
                               node->expressionType().value()->name() + "', but assigned expression is of type '" +
                               node->value()->expressionType().value()->name() + "'."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine types in array assignment."
            });
            return;
        }
    }

    void type_check(ast::ArrayAccess *node, Context &context) {
        type_check_base(node->accessExpression(), context);
        type_check_base(node->index(), context);
        const auto varType = node->accessExpression()->expressionType();
        if (!varType) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Type of the array access expression could not be determined."
            });
            return;
        }
        node->setArrayType(varType.value());
        if (const auto arrayType = dynamic_cast<ArrayType *>(varType.value().get())) {
            node->setExpressionType(arrayType->baseType());
        } else if (const auto pointerType = dynamic_cast<PointerType *>(varType.value().get())) {
            node->setExpressionType(pointerType->baseType());
        } else if (const auto sliceType = dynamic_cast<types::SliceType *>(varType.value().get())) {
            const auto dataField = sliceType->field("data");
            if (!dataField) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Internal error: slice type does not have a 'data' field."
                });
                return;
            }
            if (const auto dataPtr = std::dynamic_pointer_cast<types::PointerType>(dataField->type)) {
                node->setExpressionType(dataPtr->baseType());
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Internal error: 'data' field of slice type is not a pointer type."
                });
                return;
            }
        }
    }

    void type_check(ast::VariableAccess *node, Context &context) {
        if (node->expressionToken().lexical() == "_")
            return;
        const auto var = context.currentScope->findVariable(node->expressionToken().lexical());
        if (!var) {
            const auto functions = context.findFunctionsByName("", node->expressionToken().lexical(), false);
            if (!functions.empty()) {
                for (auto &func: functions) {
                    type_check_base(func, context);
                }
                node->setExpressionType(functions[0]->asFunctionType());
                context.currentScope->increaseFunctionUsage(functions[0]->functionSignature());
                return;
            }
        }
        if (!var) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Variable '" + node->expressionToken().lexical() + "' is not declared in this scope."
            });
            return;
        }
        if (var->type) {
            context.currentScope->increaseUsage(var->name());
            node->setExpressionType(var->type);
            node->setConstant(var->constant);
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Variable '" + node->expressionToken().lexical() + "' has no type information."
            });
        }
    }


    void type_check(ast::BinaryExpression *node, Context &context) {
        if (node->lhs()) {
            type_check_base(node->lhs().value(), context);
        }
        type_check_base(node->rhs(), context);
        if (typecheckOperatorMethod(node, context)) return;


        if (node->lhs() && node->lhs().value()->expressionType() && node->rhs()->expressionType()) {
            if (node->lhs().value()->expressionType().value()->name() != node->rhs()->expressionType().value()->
                name()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Type mismatch in binary expression: left is of type '" +
                               node->lhs().value()->expressionType().value()->name() + "', right is of type '" +
                               node->rhs()->expressionType().value()->name() + "'."
                });
                return;
            }
            // For simplicity, we assume the result type is the same as the operand types
            if (node->lhs().value()->expressionType())
                node->setExpressionType(node->lhs().value()->expressionType().value());
        } else if (!node->lhs() && node->rhs()->expressionType()) {
            // Unary operator, type is the same as the operand
            node->setExpressionType(node->rhs()->expressionType().value());
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Could not determine types of operands in binary expression."
            });
        }
        // Further type checking logic would go here...
        switch (node->binoperator()) {
            case ast::BinaryOperator::ADD:
                break;
            case ast::BinaryOperator::SUB:
                break;
            case ast::BinaryOperator::MUL:
                break;
            case ast::BinaryOperator::DIV: {
                const auto rhsValue = types::evalConstantExpression(node->rhs(), context);
                if (rhsValue.has_value() && std::holds_alternative<ast::NumberValue>(rhsValue.value())) {
                    const auto numberValue = std::get<ast::NumberValue>(rhsValue.value());
                    if (std::holds_alternative<int64_t>(numberValue) && std::get<int64_t>(numberValue) == 0) {
                        context.messages.insert({
                            .outputType = parser::OutputType::ERROR,
                            .token = node->expressionToken(),
                            .message = "Division by zero is not allowed."
                        });
                    } else if (std::holds_alternative<double>(numberValue)) {
                        if (std::get<double>(numberValue) == 0.0) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                node->expressionToken(),
                                "Division by zero is not allowed."
                            });
                        }
                    }
                }
            }

            break;
            case ast::BinaryOperator::MOD:
                if (node->lhs().value()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Modulo operator requires integer operands, but got '" +
                                   node->lhs().value()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::POW:
                break;
            case ast::BinaryOperator::AND:
                if (node->lhs().value()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Binary And operator requires integer operands, but got '" +
                        node->lhs().value()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::OR:
                if (node->lhs().value()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Binary Or operator requires integer operands, but got '" +
                        node->lhs().value()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::LEFT_SHIFT:
                if (node->lhs().value()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Left shift operator requires integer operands, but got '" +
                                   node->lhs().value()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::RIGHT_SHIFT:
                if (node->lhs().value()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Right shift operator requires integer operands, but got '" +
                                   node->lhs().value()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::NOT:
                if (node->rhs()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "The bitwise NOT operator requires an integer operand, but got '" +
                                   node->rhs()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::UNARY_MINUS:
                if (node->rhs()->expressionType().value()->typeKind() != types::TypeKind::INT
                    and node->rhs()->expressionType().value()->typeKind() != types::TypeKind::FLOAT) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "The unary minus operator requires an integer or float operand, but got '" +
                                   node->rhs()->expressionType().value()->name() + "'."
                    });
                }
                break;
            case ast::BinaryOperator::INC:
            case ast::BinaryOperator::DEC:
                if (!node->rhs()->expressionType()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Binary inc/dec operator requires integer operands, but the expression type is not known."
                    });
                } else if (node->rhs()->expressionType().value()->typeKind() != types::TypeKind::INT) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Binary inc/dec operator requires integer operands, but got '" +
                        node->rhs()->expressionType().value()->name() + "'."
                    });
                }
                if (node->rhs()->constant()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Cannot apply inc/dec operator to an immutable variable."
                    });
                }
            case ast::BinaryOperator::XOR:
                break;
        }
    }

    void type_check_funcall(ast::FunctionCallNode *node, Context &context) {
        for (auto &arg: node->args()) {
            type_check_base(arg.get(), context);
        }
        if (node->functionName() == "printf") {
            if (node->args().empty()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "'printf' expects at least one argument."
                });
                return;
            }
            // 'println' can accept any type for now
            node->setExpressionType(context.currentScope->getTypeByName("void").value());
            return;
        } else if (node->functionName() == "sizeof") {
            if (!node->args().empty()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "'sizeof' expects exactly zero arguments."
                });
                return;
            }
            if (node->genericParam() == std::nullopt) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "'sizeof' requires a generic type parameter."
                });
                return;
            }
            // 'sizeof' returns an integer type
            if (const auto type = resolveFromRawType(node->genericParam().value().get(), context.currentScope, false))
                node->setGenericType(type.value());
            node->setExpressionType(context.currentScope->getTypeByName("i64").value());
            return;
        }
        const ast::FunctionDefinitionBase *lastFunctionDefinition = nullptr;
        bool functionMatchFound = false;
        std::vector<parser::ParserMessasge> messages;
        for (const auto funcDef: context.findFunctionsByName(node->modulePathName(), node->functionName(), true)) {
            type_check_base(funcDef, context);
            lastFunctionDefinition = funcDef;
            messages.clear();
            if (funcDef->args().size() != node->args().size()) {
                continue;
            }
            bool argsMatch = true;

            for (size_t i = 0; i < funcDef->args().size(); ++i) {
                const auto argType = funcDef->args()[i].type;
                if (!node->args()[i]->expressionType() ||
                    !argType ||
                    *argType.value() != *node->args()[i]->expressionType().value()
                ) {
                    messages.push_back({
                        parser::OutputType::ERROR,
                        node->args()[i]->expressionToken(),
                        "Type mismatch for argument " + std::to_string(i + 1) + " in function '" +
                        node->functionName() + "': expected '" +
                        (funcDef->args()[i].type ? funcDef->args()[i].type.value()->name() : "unknown") +
                        "', but got '" +
                        (node->args()[i]->expressionType()
                             ? node->args()[i]->expressionType().value()->name()
                             : "unknown") + "'."
                    });
                    argsMatch = false;
                }
            }
            if (!argsMatch) {
                continue;
            }
            for (size_t i = 0; i < funcDef->args().size(); ++i) {
                const auto &arg = funcDef->args()[i];
                const auto &argNode = node->args()[i];
                if (!arg.isConstant && argNode->constant()) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = argNode->expressionToken(),
                        .message = "Mutability mismatch for argument " + arg.name.lexical() + " in function '" +
                                   node->functionName() + "': expected '" +
                                   (arg.isConstant ? "immutable" : "mutable") + "', but got '" +
                                   (argNode->constant() ? "immutable" : "mutable") + "'."
                    });
                }
            }

            if (funcDef->visibilityModifier() == ast::VisibilityModifier::PRIVATE and context.currentFunction and
                funcDef->modulePath() != context.currentFunction->modulePath()) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Function '" + node->functionName() +
                               "' is private and cannot be accessed from this module."
                });
                return;
            }

            if (funcDef->returnType() && node->genericParam()) {
                const auto rawType = funcDef->returnType().value();

                auto nonGenericType = context.currentScope->getTypeByName(rawType->fullTypeName(), false);
                if (nonGenericType) {
                    const auto param = resolveFromRawType(
                        node->genericParam().value().get(), context.currentScope, false);
                    const auto typeWithGeneric = context.currentScope->findResolvedGenericTypes(
                        rawType->typeToken.lexical(), {param.value()}, false);
                    if (!typeWithGeneric.empty()) {
                        node->setExpressionType(typeWithGeneric.at(0));
                    } else {
                        if (auto type = nonGenericType.value()->makeNonGenericType(
                            context.currentScope, {param.value()})) {
                            context.currentScope->registerType(type.value());
                            node->setExpressionType(type.value());
                        } else {
                            context.messages.insert({
                                .outputType = parser::OutputType::ERROR,
                                .token = node->expressionToken(),
                                .message = "Could not resolve return type of function '" + node->functionName() + "'."
                            });
                            return;
                        }
                    }
                }
            } else if (funcDef->resolvedReturnType()) {
                const auto type = funcDef->resolvedReturnType();
                if (!type) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Could not resolve return type of function '" + node->functionName() + "'."
                    });
                    return;
                }
                node->setExpressionType(type.value());
            } else {
                node->setExpressionType(context.currentScope->getTypeByName("void").value());
            }
            const auto modulePath = funcDef->modulePath();
            node->setNamespacePrefix(modulePath);
            node->setFunctionDefinition(funcDef);
            context.currentScope->increaseFunctionUsage(funcDef->functionSignature());
            return;
        }
        // look for variable with function name
        if (const auto var = context.currentScope->findVariable(node->functionName())) {
            if (const auto funcType = std::dynamic_pointer_cast<types::FunctionType>(var->type)) {
                if (funcType->argumentTypes().size() != node->args().size()) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Function variable '" + node->functionName() + "' expects " +
                                   std::to_string(funcType->argumentTypes().size()) + " arguments, but got " +
                                   std::to_string(node->args().size()) + "."
                    });
                } else {
                    bool argsMatch = true;
                    for (size_t i = 0; i < funcType->argumentTypes().size(); ++i) {
                        if (!node->args()[i]->expressionType() ||
                            *funcType->argumentTypes()[i] != *node->args()[i]->expressionType().value()
                        ) {
                            messages.push_back({
                                .outputType = parser::OutputType::ERROR,
                                .token = node->args()[i]->expressionToken(),
                                .message = "Type mismatch for argument " + std::to_string(i + 1) +
                                           " in function variable '" +
                                           node->functionName() + "': expected '" +
                                           funcType->argumentTypes()[i]->name() + "', but got '" +
                                           (node->args()[i]->expressionType()
                                                ? node->args()[i]->expressionType().value()->name()
                                                : "unknown") + "'."
                            });
                            argsMatch = false;
                        }
                    }
                    if (argsMatch) {
                        context.currentScope->increaseUsage(var->name());

                        node->setExpressionType(funcType->returnType());
                        functionMatchFound = true;
                        return;
                    }
                }
            } else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "'" + node->functionName() + "' is not a function."
                });
                return;
            }
        }
        if (!functionMatchFound and !node->modulePathName().empty()) {
            if (auto type = context.currentScope->getTypeByName(node->firstNamespace())) {
                if (auto structType = std::dynamic_pointer_cast<types::StructType>(type.value())) {
                    const auto &methods = structType->methods();
                    const auto methodIt = std::ranges::find_if(methods, [&](const auto &method) {
                        return method->functionName() == node->functionName() &&
                               method->args().size() == node->args().size();
                    });
                    if (methodIt != methods.end()) {
                        type_check_base(methodIt->get(), context);
                        if (methodIt->get()->expressionType()) {
                            node->setExpressionType(methodIt->get()->expressionType().value());
                            return;
                        }
                    }
                } else if (auto unionType = std::dynamic_pointer_cast<types::UnionType>(type.value())) {
                    auto variant = unionType->getVariant(node->functionName());
                    if (variant && variant->type == UnionVariantType::TUPLE) {
                        // check arguments
                        if (node->args().size() != variant->associatedTypes.size()) {
                            context.messages.insert({
                                .outputType = parser::OutputType::ERROR,
                                .token = node->expressionToken(),
                                .message = "Union variant '" + node->functionName() + "' expects " +
                                           std::to_string(variant->associatedTypes.size()) + " arguments, but got " +
                                           std::to_string(node->args().size()) + "."
                            });
                        }

                        if (unionType->isGeneric()) {
                            if (!node->args().empty()) {
                                std::vector<std::shared_ptr<VariableType> > params;
                                bool matches = true;
                                std::shared_ptr<ast::ASTNode> nonMatchingArg = nullptr;

                                for (auto &arg: node->args()) {
                                    type_check_base(arg.get(), context);
                                    if (!arg->expressionType()) {
                                        matches = false;
                                        nonMatchingArg = arg;
                                        break;
                                    }

                                    params.push_back(arg->expressionType().value());
                                }
                                if (matches) {
                                    auto types = context.currentScope->findResolvedGenericTypes(
                                        unionType->rawTypeName(), params, true);
                                    if (types.size() == 1) {
                                        context.currentScope->registerType(types[0]);
                                        unionType = std::dynamic_pointer_cast<UnionType>(types[0]);
                                        variant = unionType->getVariant(node->functionName());
                                    } else {
                                        context.messages.insert({
                                            .outputType = parser::OutputType::ERROR,
                                            .token = node->expressionToken(),
                                            .message =
                                            "The generic union type could not be resolved. No matching unique type could be found"
                                        });
                                    }
                                } else {
                                    context.messages.insert({
                                        .outputType = parser::OutputType::ERROR,
                                        .token = nonMatchingArg->expressionToken(),
                                        .message =
                                        "The generic union type could not be resolved. As the type of the argument \"" +
                                        nonMatchingArg->expressionToken().lexical() + "\" could not be resolved."
                                    });
                                }
                            }
                        }

                        for (int i = 0; i < node->args().size(); ++i) {
                            const auto &arg = node->args()[i];
                            const auto &associatedType = variant->associatedTypes[i];
                            if (!arg->expressionType() || *arg->expressionType().value() != *associatedType) {
                                context.messages.insert({
                                    .outputType = parser::OutputType::ERROR,
                                    .token = arg->expressionToken(),
                                    .message = "Type mismatch for argument " + std::to_string(i + 1) +
                                               " in union variant '" + node->functionName() + "': expected '" +
                                               associatedType->name() + "', but got '" +
                                               (arg->expressionType()
                                                    ? arg->expressionType().value()->name()
                                                    : "unknown") + "'."
                                });
                            }
                        }


                        node->setExpressionType(unionType);
                        return;
                    }
                }
            }
        }


        if (!functionMatchFound) {
            if (lastFunctionDefinition) {
                // there was a function with the same name but different arguments
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expressionToken(),
                    .message = "Function '" + node->functionName() + "' called with incorrect arguments."
                });
                for (const auto &msg: messages) {
                    context.messages.insert(msg);
                }
                return;
            }
        }

        context.messages.insert({
            .outputType = parser::OutputType::ERROR,
            .token = node->expressionToken(),
            .message = "Function '" + node->functionSignature() + "' is not declared."
        });

        // Further type checking logic would go here...
    }

    void type_check(ast::ReturnStatement *node, Context &context) {
        if (node->returnValue()) {
            type_check_base(node->returnValue().value(), context);
            if (node->returnValue().value()->nodeType() == ast::NodeType::REFERENCE_ACCESS) {
                if (const auto reference = dynamic_cast<ast::ReferenceAccess *>(node->returnValue().value())) {
                    const auto field = reference->fieldName().lexical();
                    const auto var = context.currentScope->findVariable(field, false);
                    if (!reference->constant() && var) {
                        context.messages.insert({
                            .outputType = parser::OutputType::ERROR,
                            .token = node->returnValue().value()->expressionToken(),
                            .message = "Cannot return a reference for a mutable local variable."
                        });
                    }
                }
            }
            if (node->returnValue().value()->expressionType())
                node->setExpressionType(node->returnValue().value()->expressionType().value());
            else {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->returnValue().value()->expressionToken(),
                    .message = "Could not determine type of return value."
                });
            }
        } else {
            node->setExpressionType(context.currentScope->getTypeByName("void").value());
        }
        if (context.currentFunction) {
            if (const auto returnType = context.currentFunction->resolvedReturnType()) {
                if (node->returnValue()) {
                    if (!node->returnValue().value()->expressionType()) {
                        context.messages.insert({
                            .outputType = parser::OutputType::ERROR,
                            .token = node->returnValue().value()->expressionToken(),
                            .message = "Could not determine type of return value in function '" + context.
                                       currentFunction->
                                       functionName() + "'."
                        });
                    } else if (node->expressionType() && *returnType.value() != *node->expressionType().value()) {
                        context.messages.insert({
                            .outputType = parser::OutputType::ERROR,
                            .token = node->returnValue().value()->expressionToken(),
                            .message = "Type mismatch in return statement of function '" + context.currentFunction->
                                       functionName()
                                       +
                                       "': expected '" +
                                       returnType.value()->name() +
                                       "', but got '" +
                                       node->returnValue().value()->expressionType().value()->name() + "'."
                        });
                    }
                } else if (returnType && returnType.value()->name() != "void") {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->expressionToken(),
                        .message = "Return statement in function '" + context.currentFunction->functionName() +
                                   "' must return a value of type '" +
                                   context.currentFunction->returnType().value()->fullTypeName() + "'."
                    });
                }
            } else {
                if (node->returnValue()) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = node->returnValue().value()->expressionToken(),
                        .message = "Return statement in void function '" + context.currentFunction->functionName() +
                                   "' must not return a value."
                    });
                }
            }
        }
    }


    void type_check(ast::VariableDeclaration *node, Context &context) {
        if (node->expressionType())
            return;
        const auto isToBeInfered = !node->type().has_value();
        if (isToBeInfered && !node->initialValue().has_value()) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Cannot infer type for variable '" + node->expressionToken().lexical() +
                "' without an initial value."
            });
            return;
        }
        if (isToBeInfered) {
            type_check_base(node->initialValue().value(), context);
            if (!node->initialValue().value()->expressionType()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->initialValue().value()->expressionToken(),
                    "Could not determine type of initial value for variable '" + node->expressionToken().
                    lexical() + "'."
                });
                return;
            }
            if (node->initialValue().value()->expressionType().value()->name() == "void") {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Variable '" + node->expressionToken().lexical() + "' cannot be of type 'void'."
                });
                return;
            }
            auto type = node->initialValue().value()->expressionType().value();
            node->setExpressionType(type);
        } else {
            std::set<parser::ParserMessasge> messages;
            const auto varType = resolveFromRawType(node->type().value(), context.currentScope, messages, true);
            if (!varType) {
                if (messages.empty()) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Unknown type '" + node->type().value()->fullTypeName() + "' for variable '" + node->
                        expressionToken().
                        lexical() +
                        "'."
                    });
                } else {
                    for (const auto &msg: messages) {
                        context.messages.insert(msg);
                    }
                }
                return;
            }
            if (varType.value()->name() == "void") {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Variable '" + node->expressionToken().lexical() + "' cannot be of type 'void'."
                });
                return;
            }
            node->setExpressionType(varType.value());
        }
        const auto nameToken = node->expressionToken();
        const auto varName = nameToken.lexical();
        if (context.currentScope->findVariable(varName)) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Variable '" + varName + "' is already declared in this scope."
            });
            return;
        }
        const auto varType = node->expressionType();

        if (node->initialValue()) {
            type_check_base(node->initialValue().value(), context);
            // check whenever the types match
            const auto initalType = node->initialValue().value()->expressionType();
            const auto &declaredType = node->expressionType();
            if (!initalType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->initialValue().value()->expressionToken(),
                    "Could not determine type of initial value for variable '" + node->expressionToken().
                    lexical() +
                    "'."
                });
            }
            if (initalType && declaredType && initalType.value()->name() != declaredType.value()->name()) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->initialValue().value()->expressionToken(),
                    "Type mismatch in variable initialization: variable '" + node->expressionToken().lexical() +
                    "' is of type '" + (declaredType ? declaredType.value()->name() : "unknown") +
                    "', but got initial value of type '" + (initalType ? initalType.value()->name() : "unknown") +
                    "'."
                });
            }
        }
        auto constValue = (node->initialValue())
                              ? evalConstantExpression(node->initialValue().value(), context)
                              : std::nullopt;
        context.currentScope->addVariable(varName,
                                          Variable{
                                              .nameToken = nameToken, .type = varType.value_or(nullptr),
                                              .constant = node->constant(),
                                              .value = constValue,
                                              .usage = 0
                                          });
        if (varType) {
            context.currentScope->registerType(varType.value());
        }
        if (context.currentScope->isGlobalScope() && !node->constant() && varType) {
            if (const auto slice = dynamic_cast<types::StructType *>(varType.value().get())) {
                if (slice->name() == "[u8]") {
                    // global string slices must be constant
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Global string slices must be declared as constant."
                    });
                }
                // global string slices are allowed, but they must be constant
                return;
            }
        }
    }


    void type_check(const ast::VariableAssignment *node, Context &context) {
        type_check_base(node->expression(), context);
        // check whenever the variable exists
        const auto var = context.currentScope->findVariable(node->expressionToken().lexical());
        if (!var) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Variable '" + node->expressionToken().lexical() + "' is not declared in this scope."
            });
            return;
        }
        if (var->constant) {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expressionToken(),
                .message = "Cannot assign to constant variable '" + node->expressionToken().lexical() + "'."
            });
            return;
        }
        if (node->expression()->expressionType() && var->type) {
            if (*node->expression()->expressionType().value() != *var->type) {
                context.messages.insert({
                    .outputType = parser::OutputType::ERROR,
                    .token = node->expression()->expressionToken(),
                    .message = "Type mismatch in variable assignment: variable '" + node->expressionToken().lexical() +
                               "' is of type '" + var->type->name() + "', but assigned expression is of type '" +
                               node->expression()->expressionType().value()->name() + "'."
                });
                return;
            }
        } else {
            context.messages.insert({
                .outputType = parser::OutputType::ERROR,
                .token = node->expression()->expressionToken(),
                .message = "Could not determine types in variable assignment."
            });
            return;
        }
        context.currentScope->increaseUsage(var->name());
    }

    void eval_function(ast::FunctionDefinition *node, Context &context);

    void type_check_lambda(ast::LambdaExpression *node, Context &context) {
        for (auto &raw: node->rawAnnotations()) {
            if (const auto annotationType = resolveAnnotation(raw.get(), context)) {
                node->addAnnotation(annotationType);
            }
        }
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

        if (node->returnType()) {
            if (const auto returnType = resolveFromRawType(node->returnType().value(), context.currentScope))
                node->setResolvedReturnType(returnType.value());
            else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + node->returnType().value()->fullTypeName() + "' for the lambda return."
                });
            }
        } else {
            if (const auto resolvedType = resolveRawReturnTypeFromUsage(node->block())) {
                node->setResolvedReturnType(
                    resolveFromRawType(resolvedType.value().get(), context.currentScope).value());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Could not resolve return type for lambda expression."
                });
                return;
            }
        }

        for (auto &arg: node->args()) {
            if (!arg.rawType) {
                auto resolvedType = resolveRawTypeFromUsage(node->block(), arg.name.lexical());
                if (!resolvedType) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Could not resolve type for argument '" + arg.name.lexical() + "' in lambda expression."
                    });
                    return;
                }
                arg.type = resolveFromRawType(resolvedType.value().get(), context.currentScope);
            } else {
                arg.type = resolveFromRawType(arg.rawType.value().get(), context.currentScope, true);
            }
            if (!arg.type) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + arg.rawType.value()->fullTypeName() + "' for argument '" + arg.name.lexical()
                    +
                    "'."
                });
            }
            context.currentScope->addVariable(arg.name.lexical(), Variable{
                                                  .nameToken = arg.name, .type = arg.type.value_or(nullptr),
                                                  .constant = arg.isConstant
                                              });
        }
        bool hasReturnStatement = false;
        const auto oldFunction = context.currentFunction;
        context.currentFunction = node;
        for (auto &stmt: node->block()->statements()) {
            type_check_base(stmt.get(), context);
            if (stmt->nodeType() == ast::NodeType::RETURN) {
                if (const auto returnStatement = dynamic_cast<ast::ReturnStatement *>(stmt.get())) {
                    hasReturnStatement = true;
                    if (node->resolvedReturnType()) {
                        if (returnStatement->returnValue()) {
                            if (!returnStatement->returnValue().value()->expressionType()) {
                                context.messages.insert({
                                    parser::OutputType::ERROR,
                                    returnStatement->returnValue().value()->expressionToken(),
                                    "Could not determine type of return value in function '" + node->functionName()
                                    +
                                    "'."
                                });
                            } else if (node->expressionType() && *returnStatement->returnValue().value()->
                                       expressionType().
                                       value()
                                       != *node->
                                       expressionType().value()) {
                                context.messages.insert({
                                    parser::OutputType::ERROR,
                                    returnStatement->returnValue().value()->expressionToken(),
                                    "Type mismatch in return statement of function '" + node->functionName() +
                                    "': expected '" +
                                    resolveFromRawType(node->returnType().value(), context.currentScope).value()->
                                    name()
                                    +
                                    "', but got '" +
                                    returnStatement->returnValue().value()->expressionType().value()->name() + "'."
                                });
                            }
                        } else {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                returnStatement->expressionToken(),
                                "Return statement in lambda expression '" + node->functionSignature() +
                                "' must return a value of type '" +
                                node->returnType().value()->fullTypeName() + "'."
                            });
                        }
                    } else {
                        if (returnStatement->returnValue()) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                returnStatement->returnValue().value()->expressionToken(),
                                "Return statement in void function '" + node->functionName() +
                                "' must not return a value."
                            });
                        }
                    }
                }
            }
        }


        if (node->returnType() and node->returnType().value()->fullTypeName() != "void" and !hasReturnStatement) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Lambda Expression '" + node->functionSignature() + "' must have a return statement."
            });
        }

        node->setExpressionType(node->asFunctionType());

        context.currentFunction = oldFunction;
        context.currentScope = context.currentScope->parentScope();
    }


    void type_check_funcdef(ast::FunctionDefinition *node, Context &context) {
        if (node->expressionType().has_value()) {
            if (node->resolvedReturnType()) {
                context.currentScope->rootScope()->registerType(node->resolvedReturnType().value());
            }
            return;
        }

        eval_function(node, context);
        auto oldScope = context.currentScope;
        context.currentScope = std::make_shared<Scope>(context.typeRegistry,
                                                       oldScope);

        for (auto &raw: node->rawAnnotations()) {
            if (const auto annotationType = resolveAnnotation(raw.get(), context)) {
                node->addAnnotation(annotationType);
            }
        }
        if (node->returnType()) {
            if (const auto returnType = resolveFromRawType(node->returnType().value(), context.currentScope, true)) {
                if (returnType.value()->typeKind() == TypeKind::INTERFACE) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Return type '" + returnType.value()->name() +
                        "' cannot be of interface type. Interfaces cannot be returned by value."
                    });
                }
                node->setExpressionType(returnType.value());
                node->setResolvedReturnType(returnType.value());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + node->returnType().value()->fullTypeName() + "' for the function return."
                });
            }
        } else {
            if (auto inferedReturnType = resolveRawReturnTypeFromUsage(node->block())) {
                if (const auto returnType = resolveFromRawType(inferedReturnType.value().get(), context.currentScope,
                                                               true)) {
                    if (returnType.value()->typeKind() == TypeKind::INTERFACE) {
                        context.messages.insert({
                            parser::OutputType::ERROR,
                            node->expressionToken(),
                            "Return type '" + returnType.value()->name() +
                            "' cannot be of interface type. Interfaces cannot be returned by value."
                        });
                    }
                    node->setExpressionType(returnType.value());
                    node->setResolvedReturnType(returnType.value());
                } else {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Unknown type '" + inferedReturnType.value()->fullTypeName() + "' for the function return."
                    });
                }
            } else {
                node->setExpressionType(context.currentScope->getTypeByName("void").value());
                node->setResolvedReturnType(context.currentScope->getTypeByName("void").value());
            }
        }

        for (auto &arg: node->args()) {
            if (!arg.rawType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Missing type for argument '" + arg.name.lexical()
                    +
                    "'."
                });
            } else {
                std::set<parser::ParserMessasge> messages;
                arg.type = resolveFromRawType(arg.rawType.value().get(), context.currentScope, messages, true);
                for (const auto &msg: messages) {
                    context.messages.insert(msg);
                }
                if (!arg.type) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Unknown type '" + arg.rawType.value()->fullTypeName() + "' for argument '" + arg.name.lexical()
                        +
                        "'."
                    });
                }
                if (arg.type.has_value() and arg.type.value()->typeKind() == TypeKind::INTERFACE) {
                    context.messages.insert({
                        parser::OutputType::ERROR,
                        node->expressionToken(),
                        "Argument '" + arg.name.lexical() +
                        "' cannot be of interface type. Interfaces cannot be passed by value."
                    });
                }
            }

            context.currentScope->addVariable(arg.name.lexical(), Variable{
                                                  arg.name, arg.type.value_or(nullptr), arg.isConstant
                                              });
        }
        const auto oldFunction = context.currentFunction;
        context.currentFunction = node;
        for (auto &stmt: node->block()->statements()) {
            type_check_base(stmt.get(), context);
        }
        context.currentFunction = oldFunction;
        context.endScope(false);
        context.currentScope = oldScope;
        if (node->functionName() == "main" and (!node->expressionType() or node->expressionType().value()->name() !=
                                                "i32")) {
            // main function must return i32
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "The 'main' function must have a return type of 'i32'."
            });
        }
        if (node->functionName() != "main" && node->visibilityModifier() == ast::VisibilityModifier::PRIVATE) {
            context.currentScope->registerFunctionUsage(FunctionUsage{
                .name = node->expressionToken(),
                .signature = node->functionSignature()
            });
        }

        if (node->returnType() and node->returnType().value()->fullTypeName() != "void" and !node->
            hasReturnStatement()) {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->expressionToken(),
                "Function '" + node->functionName() + "' must have a return statement."
            });
        }
        // Further type checking logic would go here...
    }

    void type_check(ast::ExternFunctionDefinition *node, Context &context) {
        if (node->expressionType().has_value())
            return;
        // Example type checking logic for a function definition
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

        for (auto &raw: node->rawAnnotations()) {
            if (const auto annotationType = resolveAnnotation(raw.get(), context)) {
                node->addAnnotation(annotationType);
            }
        }

        for (auto &arg: node->args()) {
            if (!arg.rawType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Argument '" + arg.name.lexical() + "' in extern function '" + node->functionName() +
                    "' must have a type."
                });
                continue;
            }
            arg.type = resolveFromRawType(arg.rawType.value().get(), context.currentScope);
            if (!arg.type) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + arg.rawType.value()->fullTypeName() + "' for argument '" + arg.name.lexical()
                    +
                    "'."
                });
            }
        }

        context.endScope();

        if (node->returnType()) {
            if (const auto returnType = resolveFromRawType(node->returnType().value(), context.currentScope)) {
                node->setExpressionType(returnType.value());
                node->setResolvedReturnType(returnType.value());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->expressionToken(),
                    "Unknown type '" + node->returnType().value()->fullTypeName() + "' for the function return."
                });
            }
        } else {
            node->setExpressionType(context.currentScope->getTypeByName("void").value());
            node->setResolvedReturnType(context.currentScope->getTypeByName("void").value());
        }
        // Further type checking logic would go here...
    }


    std::optional<int64_t> resolveEnumValue(const std::optional<std::shared_ptr<ast::ASTNode> > &value,
                                            Context &context) {
        if (!value)
            return std::nullopt;

        if (const auto intLiteral = dynamic_cast<ast::NumberConstant *>(value->get())) {
            return std::get<int64_t>(intLiteral->value());
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                value->get()->expressionToken(),
                "Enum variant value must be an integer literal."
            });
            return std::nullopt;
        }
    }

    std::unique_ptr<ast::ASTNode> generateInitialValueForType(const env::ValueType &value,
                                                              const std::shared_ptr<types::VariableType> &type) {
        if (auto enumType = std::dynamic_pointer_cast<types::EnumType>(type)) {
            if (!enumType->variants().empty()) {
                auto v = std::get<int64_t>(value);
                // Initialize with the first variant of the enum
                return std::make_unique<ast::EnumAccess>(
                    Token(enumType->name(), Token::IDENTIFIER, SourceLocation{})
                    , Token(enumType->variants()[v].name, Token::IDENTIFIER,
                            SourceLocation{}));
            }
        }
        if (std::holds_alternative<int64_t>(value)) {
            return std::make_unique<ast::NumberConstant>(
                Token(std::to_string(std::get<int64_t>(value)), Token::NUMBER, SourceLocation{}),
                ast::NumberType::INTEGER);
        } else if (std::holds_alternative<double>(value)) {
            return std::make_unique<ast::NumberConstant>(
                Token(std::to_string(std::get<int64_t>(value)), Token::NUMBER, SourceLocation{}),
                ast::NumberType::FLOAT);
        } else if (std::holds_alternative<std::string>(value)) {
            return std::make_unique<ast::StringConstant>(Token(std::get<std::string>(value), Token::STRING,
                                                               SourceLocation{}));
        }
        // For other types, we can return a default-constructed value or null
        return nullptr;
    }

    void registerEnvironmentVariables(const env::Environment &environment, Context &context) {
        for (const auto &[name, type, value]: environment.variables()) {
            if (auto existingVar = context.currentScope->findVariable(name)) {
                continue;
            }
            const SourceLocation sourceLocation{}; // dummy source location for environment variables
            Token varToken(name, Token::IDENTIFIER, sourceLocation);
            Token varTypeToken(type->name(), Token::IDENTIFIER, sourceLocation);
            context.module->nodes.push_back(std::make_unique<ast::VariableDeclaration>(
                varToken,
                std::make_unique<ast::RawType>(varTypeToken, ast::TypeModifier::NONE),
                true,
                generateInitialValueForType(value, type)
            ));
            type_check_base(context.module->nodes.back().get(), context);
            context.currentScope->increaseUsage(varToken.lexical());
        }
    }


    std::vector<std::shared_ptr<ast::ASTNode> > eval_if_macro(ast::IfMacro *node, Context &context) {
        type_check_base(node->condition(), context);
        std::vector<std::shared_ptr<ast::ASTNode> > resultNodes;
        if (node->condition()->expressionType()) {
            if (node->condition()->expressionType().value()->name() != "bool") {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->condition()->expressionToken(),
                    "Condition in 'if' macro must be of type 'bool', but got '" +
                    node->condition()->expressionType().value()->name() + "'."
                });
            }
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->condition()->expressionToken(),
                "Could not determine type of condition in 'if' macro."
            });
            return {};
        }
        auto constant = evalConstantExpression(node->condition(), context);
        if (constant.has_value()) {
            if (std::holds_alternative<ast::NumberValue>(constant.value())) {
                const auto conditionValue = std::get<ast::NumberValue>(constant.value());
                if (std::get<bool>(conditionValue)) {
                    for (auto &blockNode: node->ifBlock())
                        resultNodes.push_back(std::move(blockNode));
                } else {
                    for (auto &blockNode: node->elseBlock())
                        resultNodes.push_back(std::move(blockNode));
                }
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    node->condition()->expressionToken(),
                    "Condition in 'if' macro must be a boolean constant, but got a constant of type '" +
                    node->condition()->expressionType().value()->name() + "'."
                });
            }
        } else {
            context.messages.insert({
                parser::OutputType::ERROR,
                node->condition()->expressionToken(),
                "Condition in 'if' macro must be a constant expression."
            });
        }
        return resultNodes;
    }


    void eval_block(ast::BlockNode *block, Context &context) {
        std::vector<std::shared_ptr<ast::ASTNode> > resultNodes;
        for (auto &old: block->statements()) {
            switch (old->nodeType()) {
                case ast::NodeType::IF_MACRO: {
                    auto nodes = eval_if_macro(dynamic_cast<ast::IfMacro *>(old.get()), context);
                    for (auto &node: nodes) {
                        resultNodes.push_back(std::move(node));
                    }
                }
                break;
                default: {
                    resultNodes.push_back(std::move(old));
                }
            }
        }
        block->setStatements(std::move(resultNodes));
    }

    void eval_function(ast::FunctionDefinition *node, Context &context) {
        for (auto &annotation: node->rawAnnotations()) {
            resolveAnnotation(annotation.get(), context);
        }
        eval_block(node->block(), context);
    }

    static void process_struct_declaration(ast::StructDeclaration *const structDecl, Context &context) {
        std::vector<types::StructField> structFields;
        if (structDecl->expressionType()) {
            context.currentScope->registerType(structDecl->expressionType().value());
            auto structType = std::dynamic_pointer_cast<StructType>(structDecl->expressionType().value());
            for (auto &method: structType->methods()) {
                type_check_funcdef(method.get(), context);
            }
            return;
        }
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

        std::vector<std::shared_ptr<VariableType> > genericTypes;
        for (auto genericParam: structDecl->genericParams()) {
            auto genericType = std::make_shared<types::GenericType>(genericParam.lexical());
            context.currentScope->registerTypeInScope(genericType);
            genericTypes.push_back(genericType);
        }
        for (const auto &[visibility,name, type]: structDecl->fields()) {
            const auto fieldType = resolveFromRawType(type.get(), context.currentScope, true);
            if (!fieldType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    type->typeToken,
                    "Unknown type '" + type->typeToken.lexical() + "' for field '" + name.lexical() +
                    "' in struct '" + structDecl->expressionToken().lexical() + "'."
                });
                continue;
            }
            structFields.push_back({
                .visibilityModifier = visibility,
                .type = fieldType.value(),
                .name = name.lexical()
            });
        }
        std::vector<std::shared_ptr<ast::FunctionDefinition> > methods;
        methods.reserve(structDecl->methods().size());
        for (const auto &method: structDecl->methods()) {
            methods.push_back(method);
        }
        std::vector<std::shared_ptr<InterfaceType> > interfaces;
        for (const auto &interfaceName: structDecl->interfaceNames()) {
            const auto interfaceType = context.currentScope->getTypeByName(interfaceName.lexical());
            if (!interfaceType) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    interfaceName,
                    "Unknown interface '" + interfaceName.lexical() + "' implemented by struct '" +
                    structDecl->expressionToken().lexical() + "'."
                });
            } else if (interfaceType.value()->typeKind() != types::TypeKind::INTERFACE) {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    interfaceName,
                    "Type '" + interfaceName.lexical() + "' implemented by struct '" +
                    structDecl->expressionToken().lexical() + "' is not an interface."
                });
            } else {
                interfaces.push_back(
                    std::dynamic_pointer_cast<types::InterfaceType>(interfaceType.value()));
            }
            for (const auto &method: interfaces.back()->methods()) {
                bool methodImplemented = false;
                for (const auto &structMethod: methods) {
                    if (method->functionName() == structMethod->functionName()) {
                        methodImplemented = true;
                        if (structMethod->visibilityModifier() != ast::VisibilityModifier::PUBLIC) {
                            context.messages.insert({
                                .outputType = parser::OutputType::ERROR,
                                .token = structDecl->expressionToken(),
                                .message = "The method '" + method->functionSignature() +
                                           "' required by interface '" + interfaceName.lexical() + "' is not public."
                            });
                        }
                        break;
                    }
                }
                if (!methodImplemented) {
                    context.messages.insert({
                        .outputType = parser::OutputType::ERROR,
                        .token = structDecl->expressionToken(),
                        .message = "Struct '" + structDecl->expressionToken().lexical() +
                                   "' does not implement method '" + method->functionSignature() +
                                   "' required by interface '" + interfaceName.lexical() + "'."
                    });
                }
            }
        }


        auto type = std::make_shared<types::StructType>(structDecl->expressionToken().lexical(),
                                                        structFields, methods, interfaces, genericTypes);

        const auto parentScope = context.currentScope->parentScope();
        context.currentScope->registerType(type);
        for (const auto &method: type->methods()) {
            method->setParentStruct(type.get());
        }
        for (const auto &method: type->methods()) {
            type_check_funcdef(method.get(), context);
        }
        // check for duplicate type names in the same scope
        if (auto existingType = context.currentScope->getTypeByName(type->name())) {
            if (auto existingStruct = std::dynamic_pointer_cast<types::StructType>(existingType.value())) {
                //existingStruct->setMethods(type->methods());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    structDecl->expressionToken(),
                    "Type name conflict: '" + type->name() +
                    "' is already used for a different type in this scope."
                });
            }
        }

        structDecl->setExpressionType(type);
        context.endScope();
    }

    static void process_union_declaration(ast::UnionDeclaration *unionDecl, Context &context) {
        std::vector<types::UnionVariant> unionVariants;

        std::vector<std::shared_ptr<VariableType> > genericTypes;
        for (auto &genericParam: unionDecl->genericParams()) {
            auto genericType = std::make_shared<types::GenericType>(genericParam.lexical());
            context.currentScope->registerTypeInScope(genericType);
            genericTypes.push_back(genericType);
        }

        if (unionDecl->expressionType()) {
            context.currentScope->registerType(unionDecl->expressionType().value());
            if (!genericTypes.empty()) {
                context.currentScope->registerTypeAlias(unionDecl->expressionToken().lexical(),
                                                        unionDecl->expressionType().value());
            }
            return;
        }
        context.currentScope = std::make_shared<Scope>(context.typeRegistry, context.currentScope);

        for (const auto &variant: unionDecl->variants()) {
            switch (variant.type) {
                case ast::UnionVariantType::UNIT:
                    unionVariants.push_back(types::UnionVariant{
                        .type = types::UnionVariantType::UNIT,
                        .name = variant.name.lexical()
                    });
                    break;
                case ast::UnionVariantType::TUPLE: {
                    std::vector<std::shared_ptr<types::VariableType> > associatedTypes;
                    for (auto &rawType: variant.associatedRawTypes) {
                        auto type = resolveFromRawType(rawType.get(), context.currentScope, false);
                        if (!type) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                rawType->typeToken,
                                "Unknown type '" + rawType->typeToken.lexical() +
                                "' for associated type in union variant '" +
                                variant.name.lexical() + "' in union '" + unionDecl->expressionToken().lexical() +
                                "'."
                            });
                            continue;
                        }
                        associatedTypes.push_back(type.value());
                    }
                    unionVariants.push_back(types::UnionVariant{
                        .type = types::UnionVariantType::TUPLE,
                        .associatedTypes = associatedTypes,
                        .name = variant.name.lexical()
                    });
                }
                break;
                case ast::UnionVariantType::STRUCT: {
                    std::vector<StructField> fields;
                    for (const auto &[visibility, name, rawType]: variant.fields) {
                        auto type = resolveFromRawType(rawType.get(), context.currentScope, false);
                        if (!type) {
                            context.messages.insert({
                                parser::OutputType::ERROR,
                                rawType->typeToken,
                                "Unknown type '" + rawType->typeToken.lexical() + "' for field '" + name.lexical() +
                                "' in union variant '" +
                                variant.name.lexical() + "' in union '" + unionDecl->expressionToken().lexical() +
                                "'."
                            });
                            continue;
                        }
                        fields.push_back(StructField{
                            .visibilityModifier = visibility,
                            .type = type.value(),
                            .name = name.lexical()
                        });
                    }
                    unionVariants.push_back(types::UnionVariant{
                        .type = types::UnionVariantType::STRUCT,
                        .fields = fields,
                        .name = variant.name.lexical(),
                    });
                }
                break;
            }
        }
        std::vector<std::shared_ptr<ast::FunctionDefinition> > methods;
        methods.reserve(unionDecl->methods().size());
        for (const auto &method: unionDecl->methods()) {
            methods.push_back(method);
        }


        const auto type = std::make_shared<types::UnionType>(unionDecl->expressionToken().lexical(),
                                                             unionVariants, methods, genericTypes);
        const auto parentScope = context.currentScope->parentScope();
        context.currentScope->registerType(type);
        if (!genericTypes.empty()) {
            context.currentScope->registerTypeAlias(unionDecl->expressionToken().lexical(), type);
        }

        for (const auto &method: type->methods()) {
            method->setParentStruct(type.get());
        }
        for (const auto &method: type->methods()) {
            type_check_funcdef(method.get(), context);
        }

        // check for duplicate type names in the same scope
        if (const auto existingType = context.currentScope->getTypeByName(type->name())) {
            if (auto existingStruct = std::dynamic_pointer_cast<types::UnionType>(existingType.value())) {
                //existingStruct->setMethods(type->methods());
            } else {
                context.messages.insert({
                    parser::OutputType::ERROR,
                    unionDecl->expressionToken(),
                    "Type name conflict: '" + type->name() +
                    "' is already used for a different type in this scope."
                });
            }
        }

        unionDecl->setExpressionType(type);
        context.currentScope = parentScope;
    }

    void type_check_type(std::shared_ptr<VariableType> &type, Context &context) {
        if (const auto structType = std::dynamic_pointer_cast<StructType>(type)) {
            for (auto &method: structType->methods()) {
                type_check_funcdef(method.get(), context);
            }
        }
    }

    static void type_check_internal(const std::shared_ptr<parser::Module> &module,
                                    const env::Environment &environment,
                                    Context &context) {
        // if (module->isTypeChecked) {
        //     return;
        // }
        context.module = module;

        for (auto &childModule: module->modules) {
            type_check_internal(childModule, environment, context);
        }
        registerEnvironmentVariables(environment, context);

        context.module = module;

        for (const auto &externType: module->externTypes) {
            context.currentScope->registerType(
                std::make_shared<types::VariableType>(externType->fullTypeName(), types::TypeKind::VOID));
        }

        // resolve global type declarations first
        for (auto &node: module->nodes) {
            if (const auto typeDef = dynamic_cast<ast::TypeDefinition *>(node.get())) {
                type_check_base(typeDef, context);
            } else if (const auto interfaceDecl = dynamic_cast<ast::InterfaceDeclaration *>(node.get())) {
                std::vector<std::shared_ptr<ast::FunctionSignature> > methods;
                methods.reserve(interfaceDecl->methods().size());
                for (const auto &method: interfaceDecl->methods()) {
                    methods.push_back(method);
                }
                auto type = std::make_shared<types::InterfaceType>(interfaceDecl->expressionToken().lexical(),
                                                                   methods);
                context.currentScope->registerType(type);
                // for (const auto &method: type->methods()) {
                //     method->setParentInterface(type.get());
                // }
                // for (const auto &method: type->methods()) {
                //     type_check_base(method.get(), context);
                // }
            } else if (const auto unionDecls = dynamic_cast<ast::UnionDeclaration *>(node.get())) {
                process_union_declaration(unionDecls, context);
            } else if (const auto structDecl = dynamic_cast<ast::StructDeclaration *>(node.get())) {
                process_struct_declaration(structDecl, context);
            } else if (const auto enumDecl = dynamic_cast<ast::EnumDeclaration *>(node.get())) {
                std::vector<EnumVariant> enumVariants;
                int64_t nextValue = 0;
                for (const auto &value: enumDecl->variants()) {
                    const auto resolvedValue = resolveEnumValue(value.value, context).value_or(nextValue);
                    enumVariants.push_back(EnumVariant{
                        .name = value.name.lexical(),
                        .value = resolvedValue
                    });
                    nextValue = resolvedValue + 1;
                }
                auto type = std::make_shared<types::EnumType>(enumDecl->expressionToken().lexical(),
                                                              enumVariants);
                context.currentScope->registerType(type);
            }
        }
        for (auto &node: module->nodes) {
            type_check_base(node.get(), context);
        }

        for (const auto &node: module->functions) {
            type_check_base(node.get(), context);
        }
        module->isTypeChecked = true;
    }

    void type_check(const std::shared_ptr<parser::Module> &module, const env::Environment &environment,
                    const TypeCheckOptions &options,
                    TypeCheckResult &result) {
        auto context = Context{
            .options = options
        };
        type_check_internal(module, environment, context);
        for (auto &type: context.currentScope->registeredTypes()) {
            type_check_type(type, context);
        }
        result.registeredTypes = std::move(context.currentScope->registeredTypes());

        context.endScope();
        std::ranges::copy(context.messages, std::back_inserter(result.messages));
        context.currentScope = nullptr; // release scope memory
        context.module = nullptr;
    }


    void evaluate_macros(std::shared_ptr<parser::Module> &module, const env::Environment &environment,
                         TypeCheckResult &result) {
        std::vector<std::shared_ptr<ast::ASTNode> > oldNodes;
        Context context;
        context.module = module;
        registerEnvironmentVariables(environment, context);

        for (auto &stmt: module->nodes) {
            switch (stmt->nodeType()) {
                case ast::NodeType::IF_MACRO: {
                    auto nodes = eval_if_macro(dynamic_cast<ast::IfMacro *>(stmt.get()), context);
                    for (auto &node: nodes) {
                        //oldNodes.push_back(std::move(node));
                        switch (node->nodeType()) {
                            case ast::NodeType::USE_MODULE:
                                const auto useModule = dynamic_cast<ast::UseModule *>(node.get());
                                module->useModuleNodes.push_back(useModule->cloneModule());
                                break;
                        }
                    }
                }
                break;


                default: {
                    oldNodes.push_back(std::move(stmt));
                }
            }
        }
        module->nodes = std::move(oldNodes);
        std::ranges::copy(context.messages, std::back_inserter(result.messages));
        context.currentScope = nullptr; // release scope memory
        context.module = nullptr;
    }
}
