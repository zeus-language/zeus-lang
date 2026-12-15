//
// Created by stefan on 15.11.25.
//

#include "types/Scope.h"

#include <algorithm>
#include <ranges>

types::Scope::Scope(const TypeRegistry &typeRegistry,
                    const std::shared_ptr<Scope> &parentScope) : m_parentScope(parentScope),
                                                                 m_typeRegistry(typeRegistry) {
}

types::Scope::Scope() : m_parentScope(nullptr) {
}

types::Scope::~Scope() {
    m_parentScope = nullptr;
}

std::optional<std::shared_ptr<types::VariableType> > types::Scope::getTypeByName(
    const std::string &name, const bool rawGenericName) const {
    auto type = m_typeRegistry.getTypeByName(name, rawGenericName);
    if (type.has_value()) {
        return type;
    }

    if (m_parentScope != nullptr) {
        return m_parentScope->getTypeByName(name, rawGenericName);
    }

    return std::nullopt;
}

void types::Scope::registerType(const std::shared_ptr<VariableType> &type) {
    m_typeRegistry.registerType(type);
    if (m_parentScope != nullptr) {
        m_parentScope->registerType(type);
    }
}

void types::Scope::registerTypeAlias(const std::string &name, const std::shared_ptr<VariableType> &type) {
    m_typeRegistry.registerTypeAlias(name, type);
    if (m_parentScope != nullptr) {
        m_parentScope->registerTypeAlias(name, type);
    }
}

void types::Scope::registerTypeInScope(const std::shared_ptr<VariableType> &type) {
    m_typeRegistry.registerType(type);
}

void types::Scope::addVariable(const std::string &name, const Variable &var) {
    currentVariables[name] = var;
}

std::optional<types::Variable> types::Scope::findVariable(const std::string &name, bool includeParent) const {
    if (const auto it = currentVariables.find(name); it != currentVariables.end()) {
        return it->second;
    }

    if (m_parentScope != nullptr && includeParent) {
        return m_parentScope->findVariable(name);
    }

    return std::nullopt;
}

std::vector<types::Variable> types::Scope::unusedVariables() const {
    std::vector<Variable> result;
    for (const auto &variable: currentVariables | std::views::values) {
        if (variable.has_value() && variable->usage == 0) {
            result.emplace_back(variable.value());
        }
    }
    return result;
}

types::Scope *types::Scope::rootScope() const {
    if (m_parentScope) {
        return m_parentScope->rootScope();
    }
    return const_cast<Scope *>(this);
}

std::vector<std::shared_ptr<types::VariableType> > types::Scope::registeredTypes() const {
    auto types = m_typeRegistry.registeredTypes();
    if (m_parentScope != nullptr) {
        auto parentTypes = m_parentScope->registeredTypes();
        for (auto type: types) {
            std::erase_if(parentTypes,
                          [type](const auto &t) { return t->name() == type->name(); });
        }
        types.insert(types.end(), parentTypes.begin(), parentTypes.end());
    }
    return types;
}

bool types::Scope::isGlobalScope() const {
    return m_parentScope == nullptr;
}

std::optional<std::shared_ptr<types::VariableType> > types::Scope::getSliceType(
    const std::shared_ptr<VariableType> &baseType) {
    if (const auto type = m_typeRegistry.getSliceType(baseType); type.has_value()) {
        registerType(type.value());
        return type;
    }
    return std::nullopt;
}

std::optional<std::shared_ptr<types::VariableType> > types::Scope::getPointerType(
    const std::shared_ptr<VariableType> &base_type) {
    const auto type = m_typeRegistry.getPointerType(base_type);
    if (type.has_value()) {
        registerType(type.value());
        return type.value();
    }
    return std::nullopt;
}

std::optional<std::shared_ptr<types::VariableType> > types::Scope::getReferenceType(
    const std::shared_ptr<VariableType> &base_type) {
    return m_typeRegistry.getReferenceType(base_type);
}

std::optional<std::shared_ptr<types::VariableType> > types::Scope::getArrayType(
    const std::shared_ptr<VariableType> &base_type, size_t size) {
    return m_typeRegistry.getArrayType(base_type, size);
}

std::shared_ptr<types::VariableType> types::Scope::getNullPointerType() {
    return m_typeRegistry.getNullPointerType();
}

std::vector<std::shared_ptr<types::VariableType> > types::Scope::findResolvedGenericTypes(
    const std::string &rawTypeName,
    const std::vector<std::shared_ptr<VariableType> > &resolvedTypes, bool matchPartial) const {
    auto result = m_typeRegistry.findResolvedGenericTypes(rawTypeName, resolvedTypes, matchPartial);

    if (m_parentScope && result.empty()) {
        return m_parentScope->findResolvedGenericTypes(rawTypeName, resolvedTypes, matchPartial);
    }
    return result;
}

void types::Scope::increaseUsage(const std::string &name) {
    if (const auto it = currentVariables.find(name); it != currentVariables.end()) {
        it->second->usage++;
        return;
    }

    if (m_parentScope != nullptr) {
        m_parentScope->increaseUsage(name);
    }
}

std::vector<types::FunctionUsage> types::Scope::unusedFunctions() const {
    std::vector<types::FunctionUsage> result;
    for (const auto &val: currentFunctionUsage) {
        if (val.usage == 0) {
            result.emplace_back(val);
        }
    }
    return result;
}

void types::Scope::registerFunctionUsage(FunctionUsage &&usage) {
    currentFunctionUsage.emplace_back(usage);
}

void types::Scope::increaseFunctionUsage(const std::string &signature) {
    for (auto &usage: currentFunctionUsage) {
        if (usage.signature == signature) {
            usage.usage++;
            break;
        }
    }
    if (m_parentScope != nullptr) {
        m_parentScope->increaseFunctionUsage(signature);
    }
}
