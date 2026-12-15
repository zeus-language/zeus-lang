#include "llvm_backend.h"
#include <iostream>
#include "../CompilerOptions.h"
#include "ast/ASTNode.h"
#include "ast/FunctionDefinition.h"
#include "llvm/IR/PassManager.h"
#include "llvm/IR/LegacyPassManager.h"
#include "llvm/IR/Verifier.h"
#include "llvm/LTO/LTO.h"
#include "llvm/MC/TargetRegistry.h"
#include "llvm/Passes/StandardInstrumentations.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/TargetSelect.h"
#include "llvm/Support/raw_ostream.h"
#include "llvm/Target/TargetMachine.h"
#include "llvm/Target/TargetOptions.h"
#include "llvm/TargetParser/Host.h"
#include "llvm/Transforms/IPO/AlwaysInliner.h"
#include "llvm/Transforms/InstCombine/InstCombine.h"
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Transforms/IPO/GlobalDCE.h>
#include <llvm/Transforms/IPO/PartialInlining.h>
#include <llvm/Transforms/Scalar/DCE.h>
#include <llvm/Transforms/Scalar/GVN.h>
#include <llvm/Transforms/Scalar/MemCpyOptimizer.h>
#include <llvm/Transforms/Scalar/Reassociate.h>
#include <llvm/Transforms/Scalar/SCCP.h>
#include <llvm/Transforms/Scalar/Sink.h>
#include <llvm/Transforms/Scalar/LoopUnrollPass.h>
#include <llvm/Transforms/Utils/LoopSimplify.h>
#include "os/command.h"
#include "linker/linker.h"
#include "llvm_intrinsics.h"
#include "ast/ArrayAccess.h"
#include "ast/ArrayAssignment.h"
#include "ast/ArrayInitializer.h"
#include "ast/ArrayRepeatInitializer.h"
#include "ast/BinaryAssignmentExpression.h"
#include "ast/BinaryExpression.h"
#include "ast/BreakStatement.h"
#include "ast/Comparisson.h"
#include "ast/ContinueStatement.h"
#include "ast/DeferStatement.h"
#include "ast/DerefNode.h"
#include "ast/DestructureStruct.h"
#include "ast/DestructureTuple.h"
#include "ast/EnumAccess.h"
#include "ast/EnumValue.h"
#include "ast/ExternFunctionDefinition.h"
#include "ast/FieldAccess.h"
#include "ast/FieldAssignment.h"
#include "ast/ForLoop.h"
#include "ast/FunctionCallNode.h"
#include "ast/FunctionSignature.h"
#include "ast/IfCondition.h"
#include "ast/InterpolatedString.h"
#include "ast/LambdaExpression.h"
#include "ast/LogicalExpression.h"
#include "ast/MatchExpression.h"
#include "ast/MethodCallNode.h"
#include "ast/NumberConstant.h"
#include "ast/RangeExpression.h"
#include "ast/RawStringConstant.h"
#include "ast/ReferenceAccess.h"
#include "ast/ReturnStatement.h"
#include "ast/StringConstant.h"
#include "ast/StructDeclaration.h"
#include "ast/StructInitialization.h"
#include "ast/TypeCast.h"
#include "ast/VariableAccess.h"
#include "ast/VariableAssignment.h"
#include "ast/VariableDeclaration.h"
#include "ast/WhileLoop.h"
#include "llvm/IR/DIBuilder.h"
#include "parser/Parser.h"

namespace {
    struct BreakBlock {
        llvm::BasicBlock *afterLoop = nullptr;
        llvm::BasicBlock *currentLoop = nullptr;
        bool BlockUsed = false;
    };

    struct Allocation {
        llvm::AllocaInst *allocaInst = nullptr;
        std::shared_ptr<types::VariableType> type = nullptr;
    };


    struct Scope {
        std::unordered_map<std::string, Allocation> NamedAllocations;
        std::unordered_map<std::string, llvm::Value *> NamedValues;
        std::optional<std::shared_ptr<Scope> > parent = std::nullopt;

        llvm::Value *findVariable(
            const std::unique_ptr<llvm::IRBuilder<llvm::ConstantFolder, llvm::IRBuilderDefaultInserter> > &Builder,
            const std::string &name, const bool loadValue = true) {
            if (NamedValues.contains(name)) {
                return NamedValues[name];
            }
            if (NamedAllocations.contains(name)) {
                if (!loadValue)
                    return NamedAllocations.at(name).allocaInst;
                return Builder->CreateLoad(NamedAllocations[name].allocaInst->getAllocatedType(),
                                           NamedAllocations[name].allocaInst, name);
            }
            if (parent) {
                return parent.value()->findVariable(Builder, name, loadValue);
            }
            return nullptr;
        }

        llvm::AllocaInst *findNamedAllocation(const std::string &name) {
            if (NamedAllocations.contains(name)) {
                return NamedAllocations[name].allocaInst;
            }
            if (parent) {
                return parent.value()->findNamedAllocation(name);
            }
            return nullptr;
        }

        llvm::Value *findNamedValue(const std::string &name) {
            if (NamedValues.contains(name)) {
                return NamedValues[name];
            }
            if (parent) {
                return parent.value()->findNamedValue(name);
            }
            return nullptr;
        }

        bool hasNamedAllocation(const std::string &name) const {
            bool hasAlloc = NamedAllocations.contains(name);
            if (parent && !hasAlloc) {
                hasAlloc = parent.value()->hasNamedAllocation(name);
            }
            return hasAlloc;
        }

        bool hasNamedValue(const std::string &name) const {
            bool hasAlloc = NamedValues.contains(name);
            if (parent && !hasAlloc) {
                hasAlloc = parent.value()->hasNamedValue(name);
            }
            return hasAlloc;
        }

        std::shared_ptr<types::VariableType> findVariableType(const std::string &name) {
            if (NamedAllocations.contains(name)) {
                return NamedAllocations[name].type;
            }
            if (parent) {
                return parent.value()->findVariableType(name);
            }
            return nullptr;
        }


        void addNamedValue(const std::string &name, llvm::Value *value) {
            NamedValues[name] = value;
        }


        void removeNamedValue(const std::string &name) {
            NamedValues.erase(name);
        }

        void removeNamedAllocation(const std::string &name) {
            NamedAllocations.erase(name);
        }

        void clearNamedValues() {
            NamedValues.clear();
        }

        void clearNamedAllocations() {
            NamedAllocations.clear();
        }

        llvm::AllocaInst *addNamedAllocation(const std::string &name, llvm::AllocaInst *allocaInst,
                                             const std::shared_ptr<types::VariableType> &type) {
            NamedAllocations[name] = Allocation{allocaInst, type};
            return allocaInst;
        }
    };


    struct Defer {
        std::vector<ast::ASTNode *> deferedStatements;

        llvm::BasicBlock *deferBlock = nullptr;
    };
}


namespace llvm_backend {
    struct LLVMBackendState {
    private:
        std::vector<ast::FunctionDefinitionBase *> function_definition;
        std::shared_ptr<Scope> scope = std::make_shared<Scope>();

    public:
        std::unique_ptr<llvm::DIBuilder> DBuilder;
        std::unique_ptr<llvm::LLVMContext> TheContext;
        std::unique_ptr<llvm::Module> TheModule;
        std::unique_ptr<llvm::IRBuilder<llvm::ConstantFolder, llvm::IRBuilderDefaultInserter> > Builder;
        std::unique_ptr<llvm::FunctionPassManager> TheFPM;
        std::unique_ptr<llvm::FunctionAnalysisManager> TheFAM;
        std::unique_ptr<llvm::ModuleAnalysisManager> TheMAM;
        std::unique_ptr<llvm::ModulePassManager> TheMPM;
        std::unique_ptr<llvm::PassInstrumentationCallbacks> ThePIC;
        std::unique_ptr<llvm::StandardInstrumentations> TheSI;
        BreakBlock currentBreakBlock;
        llvm::Triple target;
        std::vector<Defer> deferStack;

        std::vector<std::string> linkerFlags;

        std::vector<llvm::AllocaInst *> lifeTimeValues;


        llvm::Value *findVariable(const std::string &name, const bool loadValue = true) const {
            return scope->findVariable(Builder, name, loadValue);
        }

        llvm::AllocaInst *findNamedAllocation(const std::string &name) const {
            return scope->findNamedAllocation(name);
        }

        std::shared_ptr<types::VariableType> findVariableType(const std::string &name) const {
            return scope->findVariableType(name);
        }

        void registerFunction(ast::FunctionDefinitionBase *function) {
            function_definition.emplace_back(function);
        }

        void addNamedValue(const std::string &name, llvm::Value *value) const {
            scope->addNamedValue(name, value);
        }

        void removeNamedAllocation(const std::string &name) const {
            scope->removeNamedAllocation(name);
        }

        void clearNamedValues() const {
            scope->clearNamedValues();
        }

        void clearNamedAllocations() const {
            scope->clearNamedAllocations();
        }

        void newScope() const {
            scope->parent = std::make_shared<Scope>(*scope);
        }

        void swapScope() {
            if (scope->parent.has_value()) {
                scope = scope->parent.value();
            } else {
                scope = std::make_shared<Scope>();
            }
        }

        llvm::AllocaInst *addNamedAllocation(const std::string &name, llvm::AllocaInst *allocaInst,
                                             const std::shared_ptr<types::VariableType> &type) const {
            return scope->addNamedAllocation(name, allocaInst, type);
        }

        std::optional<ast::FunctionDefinitionBase *> findFunction(const std::string &name) {
            for (auto &f: function_definition) {
                if (f->functionName() == name) {
                    return f;
                }
            }
            return std::nullopt;
        }

        void addExternalLibrary(const std::string &value) {
            if (target.getOS() == llvm::Triple::Win32 and value == "m") {
                return;
            }
            linkerFlags.emplace_back(value);
        }

        struct DebugInfo {
            std::unordered_map<std::string, llvm::DICompileUnit *> compileUnits;
            llvm::DICompileUnit *TheCU = nullptr;
            std::vector<llvm::DIScope *> LexicalBlocks;
        } KSDbgInfo;


        Defer &findDeferForBlock(llvm::BasicBlock *block) {
            for (auto &defer: deferStack) {
                if (defer.deferBlock == block) {
                    return defer;
                }
            }
            deferStack.emplace_back();
            deferStack.back().deferBlock = block;
            return deferStack.back();
        }

        void removeDeferForBlock(llvm::BasicBlock *block) {
            std::erase_if(deferStack,
                          [block](const Defer &defer) { return defer.deferBlock == block; });
        }

        llvm::AllocaInst *AllocVariable(llvm::Type *type, const std::string &name) const {
            const auto currentFunction = Builder->GetInsertBlock()->getParent();
            llvm::IRBuilder<> TmpB(&currentFunction->getEntryBlock(), currentFunction->getEntryBlock().begin());

            return TmpB.CreateAlloca(type, nullptr, name);
        }
    };


    void initializeLLVMBackend() {
        using namespace llvm;
        using namespace llvm::sys;
        // Initialize the target registry etc.InitializeAllTargetInfos();
        // InitializeAllTargets();
        // InitializeAllTargetMCs();
        // InitializeAllAsmParsers();
        // InitializeAllAsmPrinters();

        InitializeNativeTarget();
        InitializeNativeTargetAsmParser();
        InitializeNativeTargetAsmPrinter();
    }

    static llvm::Type *resolveLlvmType(const std::shared_ptr<types::VariableType> &value, LLVMBackendState &context,
                                       bool functionTypeAsPointer = true, bool unnamedType = false);


    static llvm::StructType *checkAndGenerateVTableForInterface(
        const std::shared_ptr<types::VariableType> &interfaceTypeinterfaceType,
        LLVMBackendState &context) {
        if (const auto &interfaceType = std::dynamic_pointer_cast<types::InterfaceType>(interfaceTypeinterfaceType)) {
            const auto vtableName = interfaceType->linkageName() + "_vtable";
            const auto cached_type = llvm::StructType::getTypeByName(*context.TheContext, vtableName);

            if (cached_type == nullptr) {
                std::vector<llvm::Type *> vtableTypes;
                for (const auto &method: interfaceType->methods()) {
                    vtableTypes.emplace_back(resolveLlvmType(method->asFunctionType(), context, true));
                }
                return llvm::StructType::create(*context.TheContext, vtableTypes, vtableName);
            }
            return cached_type;
        }
        return nullptr;
    }

    void generateVTableForInterfaceAndStruct(const std::shared_ptr<types::StructType> &structType,
                                             const std::shared_ptr<types::InterfaceType> &interfaceType,
                                             LLVMBackendState &context) {
        const auto vtableName = structType->linkageName() + "_" + interfaceType->linkageName() + "_vtable";
        if (context.TheModule->getGlobalVariable(vtableName, true) == nullptr) {
            const auto type = checkAndGenerateVTableForInterface(interfaceType, context);
            auto methodPointers = std::vector<llvm::Constant *>();
            for (const auto &methodSignature: interfaceType->methods()) {
                const auto methodDef = structType->getMethodByName(methodSignature->functionName());
                if (methodDef == nullptr) {
                    std::cerr << "Struct " << structType->name() << " does not implement method " << methodSignature->
                            functionName() << " of interface " << interfaceType->name() << std::endl;
                    exit(1);
                }
                const auto methodDefFuncType = methodDef->asFunctionType();
                const auto methodFuncType = methodSignature->asFunctionType();

                std::string mangleName(structType->name());
                mangleName += "::" + methodDef->functionSignature();
                auto method = context.TheModule->getFunction(mangleName);
                if (method == nullptr) {
                    std::cerr << "Method " << mangleName << " not found for struct "
                            << structType->name() << std::endl;
                    for (const auto &f: context.TheModule->functions()) {
                        std::cerr << "Available function: " << f.getName().str() << std::endl;
                    }
                    exit(1);
                }

                methodPointers.push_back(method);
            }
            const auto initializer = llvm::ConstantStruct::get(
                type, methodPointers);

            llvm::GlobalVariable *vtable = new llvm::GlobalVariable(*context.TheModule, type, true,
                                                                    llvm::GlobalValue::PrivateLinkage,
                                                                    initializer, vtableName);
        }
    }

    static llvm::Type *resolveStructType(const std::shared_ptr<types::StructType> &structType,
                                         LLVMBackendState &context,
                                         bool unnamedType) {
        const auto typeName = structType->linkageName();
        const auto cached_type = llvm::StructType::getTypeByName(*context.TheContext, typeName);
        if (cached_type == nullptr or unnamedType) {
            std::vector<llvm::Type *> types;
            for (const auto &interfaceType: structType->interfaces()) {
                types.emplace_back(llvm::PointerType::getUnqual(*context.TheContext));
                generateVTableForInterfaceAndStruct(structType, interfaceType, context);
            }
            for (const auto &[visibility,type, _]: structType->fields()) {
                types.emplace_back(resolveLlvmType(type, context));
            }


            if (unnamedType)
                return llvm::StructType::get(*context.TheContext, types);

            return llvm::StructType::create(*context.TheContext, types, typeName, false);
        }
        return cached_type;
    }


    static llvm::Type *resolveUnionType(const std::shared_ptr<types::UnionType> &unionType,
                                        const LLVMBackendState &context, bool unnamedType) {
        size_t maxTypeSize = 4;
        const llvm::DataLayout &DL = context.TheModule->getDataLayout();

        for (auto &variant: unionType->variants()) {
            size_t typeSize = 4; // tag

            switch (variant.type) {
                case types::UnionVariantType::UNIT:
                    break;
                case types::UnionVariantType::TUPLE: {
                    for (const auto &type: variant.associatedTypes) {
                        const auto llvmType = resolveLlvmType(type, const_cast<LLVMBackendState &>(context));
                        if (llvmType == nullptr)
                            return nullptr;
                        typeSize += DL.getTypeAllocSize(llvmType);
                    }
                    break;
                }
                case types::UnionVariantType::STRUCT: {
                    for (const auto &field: variant.fields) {
                        const auto llvmType = resolveLlvmType(field.type, const_cast<LLVMBackendState &>(context));
                        if (llvmType == nullptr)
                            return nullptr;
                        typeSize += DL.getTypeAllocSize(llvmType);
                    }
                    break;
                }
            }
            maxTypeSize = std::max(maxTypeSize, typeSize);
        }
        return llvm::ArrayType::get(llvm::Type::getInt8Ty(*context.TheContext), maxTypeSize);
    }

    llvm::Type *resolveLlvmType(const std::shared_ptr<types::VariableType> &value, LLVMBackendState &context,
                                const bool functionTypeAsPointer, const bool unnamedType) {
        assert(value != nullptr && "Type is null");
        if (const auto &intType = std::dynamic_pointer_cast<types::IntegerType>(value)) {
            //return llvm::Type::getIntNTy(*context.TheContext, intType->size() * 8);
            return llvm::IntegerType::get(*context.TheContext, intType->size() * 8);
        }
        if (const auto &structType = std::dynamic_pointer_cast<types::StructType>(value)) {
            return resolveStructType(structType, context, unnamedType);
        }

        switch (value->typeKind()) {
            case types::TypeKind::INT:
                break;
            case types::TypeKind::FLOAT:
                return context.Builder->getFloatTy();
            case types::TypeKind::DOUBLE:
                return context.Builder->getDoubleTy();
            case types::TypeKind::STRING:
                return llvm::PointerType::getUnqual(*context.TheContext);
            case types::TypeKind::BOOL:
                return llvm::Type::getInt1Ty(*context.TheContext);
            case types::TypeKind::VOID:
                return llvm::Type::getVoidTy(*context.TheContext);
            case types::TypeKind::ENUM:
                return context.Builder->getInt32Ty();
            case types::TypeKind::STRUCT:
                break;
            case types::TypeKind::GENERIC:
                assert(false && "Generic types should be resolved before LLVM codegen");
                return nullptr;
            case types::TypeKind::FUNCTION:
                if (functionTypeAsPointer)
                    return llvm::PointerType::getUnqual(*context.TheContext);

                if (const auto &funcType = std::dynamic_pointer_cast<types::FunctionType>(value)) {
                    std::vector<llvm::Type *> argTypes;
                    for (const auto &argType: funcType->argumentTypes()) {
                        const auto llvmArgType = resolveLlvmType(argType, context);
                        if (llvmArgType == nullptr)
                            return nullptr;
                        argTypes.push_back(llvmArgType);
                    }
                    const auto returnType = resolveLlvmType(funcType->returnType(), context);
                    if (returnType == nullptr)
                        return nullptr;
                    return llvm::FunctionType::get(returnType, argTypes, false);
                }
                break;
            case types::TypeKind::ARRAY:
                if (const auto &arrayType = std::dynamic_pointer_cast<types::ArrayType>(value)) {
                    const auto baseType = resolveLlvmType(arrayType->baseType(), context);
                    if (baseType == nullptr)
                        return nullptr;
                    return llvm::ArrayType::get(baseType, arrayType->size());
                }
                break;
            case types::TypeKind::POINTER:
                return llvm::PointerType::getUnqual(*context.TheContext);
            case types::TypeKind::SLICE:
                break;
            case types::TypeKind::INTERFACE:
                checkAndGenerateVTableForInterface(value, context);
                return llvm::PointerType::getUnqual(*context.TheContext);
            case types::TypeKind::UNION:
                return resolveUnionType(std::dynamic_pointer_cast<types::UnionType>(value), context, unnamedType);
        }
        assert(false && "Unknown type");
        return nullptr;
    }

    bool canStructBeAValue(const std::shared_ptr<types::VariableType> &structType, LLVMBackendState &context) {
        const auto llvmStructType = resolveLlvmType(structType, context);
        const auto dataLayout = llvm::DataLayout(context.TheModule.get());
        const auto _struct = llvm::cast<llvm::StructType>(llvmStructType);
        const auto pointerSize = dataLayout.getPointerSize();
        return _struct->getNumElements() <= 2 || (
                   _struct->getScalarSizeInBits() > 0 && _struct->getScalarSizeInBits() <= pointerSize * 8);
    }

    llvm::GlobalVariable *getOrCreateGlobalString(const LLVMBackendState &llvmState, const std::string &value,
                                                  const std::string &name) {
        auto _name = name;
        if (_name.empty()) {
            const auto hash = std::hash<std::string>{}(value);
            _name = "string." + std::to_string(hash);
        }

        if (const auto var = llvmState.TheModule->getGlobalVariable(_name, true))
            return var;
        return llvmState.Builder->CreateGlobalString(value, _name, 0, llvmState.TheModule.get());
    }


    llvm::Value *codegen(const ast::ReturnStatement *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::FunctionCallNode *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::NumberConstant *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::StringConstant *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::RawStringConstant *node, const LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::VariableDeclaration *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::VariableAssignment *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::VariableAccess *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::BinaryExpression *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::IfCondition *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::WhileLoop *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::LogicalExpression *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::Comparisson *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ForLoop *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::BreakStatement *, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ContinueStatement *, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ArrayInitializer *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ArrayRepeatInitializer *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ArrayAccess *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ArrayAssignment *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::TypeCast *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::StructInitialization *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::FieldAccess *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::FieldAssignment *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(const ast::ReferenceAccess *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::MatchExpression *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::EnumAccess *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::EnumValue *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::MethodCallNode *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::BlockNode *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::DeferStatement *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::DerefNode *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::LambdaExpression *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::InterpolatedString *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::DestructureStruct *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::DestructureTuple *node, LLVMBackendState &llvmState);

    llvm::Value *codegen(ast::BinaryAssignmentExpression *node, LLVMBackendState &llvmState);

    void emitLocation(ast::ASTNode *ast, LLVMBackendState &llvmState) {
        if (!llvmState.DBuilder)
            return;
        auto *Builder = llvmState.Builder.get();
        auto *TheCU = llvmState.KSDbgInfo.TheCU;
        if (!ast)
            return Builder->SetCurrentDebugLocation(llvm::DebugLoc());
        const auto &sourceLocation = ast->expressionToken().source_location;
        llvm::DIScope *Scope;
        if (llvmState.KSDbgInfo.LexicalBlocks.empty())
            Scope = TheCU;
        else
            Scope = llvmState.KSDbgInfo.LexicalBlocks.back();
        if (Scope)
            Builder->SetCurrentDebugLocation(
                llvm::DILocation::get(Scope->getContext(), sourceLocation.row, sourceLocation.col, Scope));
    }


    llvm::Value *codegen_base(ast::ASTNode *node, LLVMBackendState &llvmState) {
        assert(node && "node is not null");
        emitLocation(node, llvmState);
        if (const auto returnStatement = dynamic_cast<ast::ReturnStatement *>(node)) {
            return llvm_backend::codegen(returnStatement, llvmState);
        }
        if (const auto functionCall = dynamic_cast<ast::FunctionCallNode *>(node)) {
            return llvm_backend::codegen(functionCall, llvmState);
        }
        if (const auto number = dynamic_cast<ast::NumberConstant *>(node)) {
            return llvm_backend::codegen(number, llvmState);
        }
        if (const auto string = dynamic_cast<ast::StringConstant *>(node)) {
            return llvm_backend::codegen(string, llvmState);
        }
        if (const auto rawstring = dynamic_cast<ast::RawStringConstant *>(node)) {
            return llvm_backend::codegen(rawstring, llvmState);
        }
        if (const auto varDecl = dynamic_cast<ast::VariableDeclaration *>(node)) {
            return llvm_backend::codegen(varDecl, llvmState);
        }
        if (const auto assignment = dynamic_cast<ast::VariableAssignment *>(node)) {
            return llvm_backend::codegen(assignment, llvmState);
        }
        if (const auto varAccess = dynamic_cast<ast::VariableAccess *>(node)) {
            return llvm_backend::codegen(varAccess, llvmState);
        }
        if (const auto binExpr = dynamic_cast<ast::BinaryExpression *>(node)) {
            return llvm_backend::codegen(binExpr, llvmState);
        }
        if (const auto ifCond = dynamic_cast<ast::IfCondition *>(node)) {
            return llvm_backend::codegen(ifCond, llvmState);
        }
        if (const auto logExpr = dynamic_cast<ast::LogicalExpression *>(node)) {
            return llvm_backend::codegen(logExpr, llvmState);
        }
        if (const auto comp = dynamic_cast<ast::Comparisson *>(node)) {
            return llvm_backend::codegen(comp, llvmState);
        }
        if (const auto whileLoop = dynamic_cast<ast::WhileLoop *>(node)) {
            return llvm_backend::codegen(whileLoop, llvmState);
        }
        if (const auto forLoop = dynamic_cast<ast::ForLoop *>(node)) {
            return llvm_backend::codegen(forLoop, llvmState);
        }
        if (const auto breakStmt = dynamic_cast<ast::BreakStatement *>(node)) {
            return llvm_backend::codegen(breakStmt, llvmState);
        }
        if (const auto continueStmt = dynamic_cast<ast::ContinueStatement *>(node)) {
            return llvm_backend::codegen(continueStmt, llvmState);
        }
        if (const auto arrayInit = dynamic_cast<ast::ArrayInitializer *>(node)) {
            return llvm_backend::codegen(arrayInit, llvmState);
        }
        if (const auto arrayAccess = dynamic_cast<ast::ArrayAccess *>(node)) {
            return llvm_backend::codegen(arrayAccess, llvmState);
        }
        if (const auto arrayAssign = dynamic_cast<ast::ArrayAssignment *>(node)) {
            return llvm_backend::codegen(arrayAssign, llvmState);
        }
        if (const auto typeCast = dynamic_cast<ast::TypeCast *>(node)) {
            return llvm_backend::codegen(typeCast, llvmState);
        }
        if (const auto structInit = dynamic_cast<ast::StructInitialization *>(node)) {
            return llvm_backend::codegen(structInit, llvmState);
        }
        if (const auto fieldAccess = dynamic_cast<ast::FieldAccess *>(node)) {
            return llvm_backend::codegen(fieldAccess, llvmState);
        }
        if (const auto fieldAssign = dynamic_cast<ast::FieldAssignment *>(node)) {
            return llvm_backend::codegen(fieldAssign, llvmState);
        }
        if (const auto refAccess = dynamic_cast<ast::ReferenceAccess *>(node)) {
            return llvm_backend::codegen(refAccess, llvmState);
        }
        if (const auto matchExpr = dynamic_cast<ast::MatchExpression *>(node)) {
            return llvm_backend::codegen(matchExpr, llvmState);
        }
        if (const auto enumAccess = dynamic_cast<ast::EnumAccess *>(node)) {
            return llvm_backend::codegen(enumAccess, llvmState);
        }
        if (const auto enumValue = dynamic_cast<ast::EnumValue *>(node)) {
            return llvm_backend::codegen(enumValue, llvmState);
        }
        if (const auto methodCall = dynamic_cast<ast::MethodCallNode *>(node)) {
            return llvm_backend::codegen(methodCall, llvmState);
        }
        if (const auto arayRepeatInit = dynamic_cast<ast::ArrayRepeatInitializer *>(node)) {
            return llvm_backend::codegen(arayRepeatInit, llvmState);
        }
        if (const auto blockNode = dynamic_cast<ast::BlockNode *>(node)) {
            return llvm_backend::codegen(blockNode, llvmState);
        }
        if (const auto deferNode = dynamic_cast<ast::DeferStatement *>(node)) {
            return llvm_backend::codegen(deferNode, llvmState);
        }
        if (const auto derefNode = dynamic_cast<ast::DerefNode *>(node)) {
            return llvm_backend::codegen(derefNode, llvmState);
        }
        if (const auto lambdaExpr = dynamic_cast<ast::LambdaExpression *>(node)) {
            return llvm_backend::codegen(lambdaExpr, llvmState);
        }
        if (const auto interpolatedString = dynamic_cast<ast::InterpolatedString *>(node)) {
            return llvm_backend::codegen(interpolatedString, llvmState);
        }
        if (const auto destructuredStruct = dynamic_cast<ast::DestructureStruct *>(node)) {
            return llvm_backend::codegen(destructuredStruct, llvmState);
        }
        if (const auto destructuredTuple = dynamic_cast<ast::DestructureTuple *>(node)) {
            return llvm_backend::codegen(destructuredTuple, llvmState);
        }
        if (const auto binaryAssign = dynamic_cast<ast::BinaryAssignmentExpression *>(node)) {
            return llvm_backend::codegen(binaryAssign, llvmState);
        }

        // Handle other node types or throw an error
        assert(false && "Unknown AST node type for code generation");
        return nullptr; // Placeholder
    }

    static void createMemCpy(const LLVMBackendState &llvmState, llvm::Value *dest, llvm::Value *src,
                             llvm::Type *fieldtype) {
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

        const size_t size = DL.getTypeAllocSize(fieldtype);

        if (!src->getType()->isPointerTy()) {
            src = llvm::getLoadStorePointerOperand(src);
        }

        llvmState.Builder->CreateMemCpy(dest, llvm::MaybeAlign(), src, llvm::MaybeAlign(), size);
    }

    llvm::Value *codegen(ast::DestructureStruct *node, LLVMBackendState &llvmState) {
        const auto type = node->expressionType().value();
        const auto unionType = std::dynamic_pointer_cast<types::UnionType>(type);
        const size_t enumValue = unionType->getVariantIndex(node->expressionToken().lexical());
        const auto variant = unionType->getVariant(node->expressionToken().lexical());
        const auto unionPointer = codegen_base(node->accessNode(), llvmState);
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

        for (auto &member: node->memberNames()) {
            types::StructField structField;
            size_t offset = 4;
            switch (variant->type) {
                case types::UnionVariantType::STRUCT:
                    for (const auto &field: variant.value().fields) {
                        if (field.name == member.lexical()) {
                            structField = field;
                            break;
                        }
                        offset += DL.getTypeAllocSize(resolveLlvmType(field.type, llvmState));
                    }
                    break;
                default:
                    assert(false && "Destructuring non-struct union variant is not supported");
            }
            const auto fieldType = resolveLlvmType(structField.type, llvmState);
            const auto arrayValue = llvmState.Builder->CreateConstGEP1_32(
                llvmState.Builder->getInt8Ty(), unionPointer, offset, structField.name);
            const auto value = llvmState.Builder->CreateLoad(fieldType, arrayValue, structField.name);
            if (fieldType->isStructTy()) {
                const auto dest = llvmState.Builder->CreateAlloca(fieldType, nullptr, member.lexical());
                createMemCpy(llvmState, dest, arrayValue, fieldType);
                llvmState.addNamedValue(member.lexical(), dest);
            } else {
                llvmState.addNamedValue(member.lexical(), value);
            }
        }
        return llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue);
    }

    llvm::Value *codegen(ast::DestructureTuple *node, LLVMBackendState &llvmState) {
        const auto type = node->expressionType().value();
        const auto unionType = std::dynamic_pointer_cast<types::UnionType>(type);
        const size_t enumValue = unionType->getVariantIndex(node->expressionToken().lexical());
        const auto variant = unionType->getVariant(node->expressionToken().lexical());
        assert(node->accessNode() && "access node is required");
        auto unionPointer = codegen_base(node->accessNode(), llvmState);
        if (unionPointer->getType()->isArrayTy()) {
            if (const auto tmp = llvm::getLoadStorePointerOperand(unionPointer)) {
                unionPointer = tmp;
            }
        }
        size_t index = 0;
        size_t offset = 4;
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

        for (auto &member: node->memberNames()) {
            const auto fieldType = resolveLlvmType(variant.value().associatedTypes.at(index), llvmState);
            const auto arrayValue = llvmState.Builder->CreateConstGEP1_32(
                llvmState.Builder->getInt8Ty(), unionPointer, offset, member.lexical());
            const auto value = llvmState.Builder->CreateLoad(fieldType, arrayValue, member.lexical());
            if (fieldType->isStructTy()) {
                const auto dest = llvmState.Builder->CreateAlloca(fieldType, nullptr, member.lexical());
                createMemCpy(llvmState, dest, arrayValue, fieldType);
                llvmState.addNamedValue(member.lexical(), dest);
            } else {
                llvmState.addNamedValue(member.lexical(), value);
            }
            offset += DL.getTypeAllocSize(fieldType);
            index++;
        }
        return llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue);
    }

    llvm::Value *codegen(ast::InterpolatedString *node, LLVMBackendState &llvmState) {
        for (const auto &part: node->nodes()) {
            const auto value = codegen_base(part.get(), llvmState);
        }
        return codegen_base(node->accessNode().get(), llvmState);
    }

    llvm::Value *codegen(ast::DerefNode *node, LLVMBackendState &llvmState) {
        const auto value = codegen_base(node->accessNode(), llvmState);
        return (!value->getType()->isPointerTy()) ? getLoadStorePointerOperand(value) : value;
    }

    llvm::Value *codegen(ast::DeferStatement *node, LLVMBackendState &llvmState) {
        auto &[deferedStatements, deferBlock] = llvmState.findDeferForBlock(llvmState.Builder->GetInsertBlock());
        deferedStatements.push_back(node->deferredNode());
        return nullptr;
    }


    llvm::Value *codegen(ast::BlockNode *node, LLVMBackendState &llvmState) {
        llvm::Value *lastValue = nullptr;
        const auto block = llvmState.Builder->GetInsertBlock();

        for (const auto &statement: node->statements()) {
            lastValue = codegen_base(statement.get(), llvmState);
        }

        auto &defer = llvmState.findDeferForBlock(block);
        for (auto deferedExpression: defer.deferedStatements) {
            codegen_base(deferedExpression, llvmState);
        }
        llvmState.removeDeferForBlock(block);

        return lastValue;
    }

    llvm::Value *codegen(ast::EnumValue *node, LLVMBackendState &llvmState) {
        if (const auto enumType = std::dynamic_pointer_cast<types::EnumType>(node->expressionType().value())) {
            const auto enumVariant = enumType->getVariantByName(node->variantName().lexical());
            if (!enumVariant) {
                throw std::runtime_error("Enum value not found: " + node->variantName().lexical());
            }
            const auto enumValue = enumVariant.value().value;
            return llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue);
        }
        if (const auto unionType = std::dynamic_pointer_cast<types::UnionType>(node->expressionType().value())) {
            const auto enumValue = unionType->getVariantIndex(node->variantName().lexical());
            return llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue);
        }
        assert(false && "EnumValue node does not have an EnumType or UnionType");
        return nullptr;
    }

    llvm::Value *codegen(ast::EnumAccess *node, LLVMBackendState &llvmState) {
        if (const auto enumType = std::dynamic_pointer_cast<types::EnumType>(node->expressionType().value())) {
            const auto enumVariant = enumType->getVariantByName(node->variantName().lexical());
            if (!enumVariant) {
                throw std::runtime_error("Enum value not found: " + node->variantName().lexical());
            }
            const auto enumValue = enumVariant.value().value;
            return llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue);
        }
        if (const auto unionType = std::dynamic_pointer_cast<types::UnionType>(node->expressionType().value())) {
            const auto enumValue = unionType->getVariantIndex(node->variantName().lexical());
            const auto type = resolveLlvmType(unionType, llvmState);
            const auto allocValue = llvmState.Builder->CreateAlloca(type, nullptr, node->variantName().lexical());
            llvmState.Builder->CreateStore(llvm::ConstantInt::get(llvmState.Builder->getInt32Ty(), enumValue),
                                           allocValue);
            return allocValue;
        }
        assert(false && "EnumAccess node does not have an EnumType or UnionType");
        return nullptr;
    }

    llvm::Value *codegen(const ast::ReferenceAccess *node, LLVMBackendState &llvmState) {
        const auto value = codegen_base(node->accessNode(), llvmState);
        assert(value != nullptr && "Reference access base value is null");
        if (!value->getType()->isPointerTy()) {
            return getLoadStorePointerOperand(value);
        }
        assert(value->getType()->isPointerTy() && "Reference access base value is not pointer");
        return value;
    }


    llvm::Value *codegen(ast::MatchExpression *node, LLVMBackendState &llvmState) {
        auto value = codegen_base(node->accessNode(), llvmState);
        const auto resultType = resolveLlvmType(node->expressionType().value(), llvmState);
        const auto result = (!resultType->isVoidTy())
                                ? llvmState.Builder->CreateAlloca(resultType, nullptr, "match_result")
                                : nullptr;
        auto accessNodeType = node->accessNode()->expressionType().value();
        if (auto refType = std::dynamic_pointer_cast<
            types::ReferenceType>(accessNodeType)) {
            accessNodeType = refType->baseType();
            // auto type = resolveLlvmType(accessNodeType, llvmState);
        }
        if (value->getType()->isArrayTy()) {
            if (const auto tmp = llvm::getLoadStorePointerOperand(value)) {
                value = tmp;
            }
        }

        if (auto unionType = std::dynamic_pointer_cast<
            types::UnionType>(accessNodeType)) {
            //assert(value->getType()->isArrayTy() && "union is an llvm array type");
            value = llvmState.Builder->CreateLoad(llvmState.Builder->getInt32Ty(), value, "match_union_value");
        }
        const auto function = llvmState.Builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *defaultBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "default", function);
        llvm::BasicBlock *defaultStep2Block = llvm::BasicBlock::Create(*llvmState.TheContext, "defaultStep2", function);
        llvm::BasicBlock *endBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "caseEnd", function);
        const auto switchInstruction = llvmState.Builder->CreateSwitch(value, defaultBlock,
                                                                       node->matchCases().size() + 1);
        for (const auto &[selectorNodes, expression]: node->matchCases()) {
            if (selectorNodes.at(0)->expressionToken().lexical() == "_")
                continue;

            if (dynamic_cast<ast::RangeExpression *>(selectorNodes.at(0).get())) {
                continue;
            }
            const auto selectorBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "case", function);
            llvmState.Builder->SetInsertPoint(selectorBlock);
            for (auto &selectorNode: selectorNodes) {
                const auto selectorValue = codegen_base(selectorNode.get(), llvmState);
                switchInstruction->addCase(llvm::cast<llvm::ConstantInt>(selectorValue), selectorBlock);
            }


            const auto tmpResult = codegen_base(expression.get(), llvmState);
            if (result != nullptr)
                createMemCpy(llvmState, result, tmpResult, resultType);
            llvmState.Builder->CreateBr(endBlock);
        }
        llvmState.Builder->SetInsertPoint(defaultBlock);
        bool isSigned = node->expressionType().value()->isSignedNumberType();
        for (const auto &[selectorNodes, expression]: node->matchCases()) {
            if (const auto range = dynamic_cast<ast::RangeExpression *>(selectorNodes.at(0).get())) {
                const auto startValue = codegen_base(range->start(), llvmState);
                const auto endValue = codegen_base(range->end(), llvmState);
                const auto isInclusive = range->isInclusive();
                const auto rangeBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "rangeCheck", function);
                llvmState.Builder->CreateBr(rangeBlock);

                llvmState.Builder->SetInsertPoint(rangeBlock);
                const auto greaterEqualInst = (isSigned) ? llvm::ICmpInst::ICMP_SGE : llvm::ICmpInst::ICMP_UGE;
                const auto greaterEqual = llvmState.Builder->CreateICmp(greaterEqualInst, value,
                                                                        startValue,
                                                                        "range_start_check");
                auto rangeEndCheckInst = (isSigned) ? llvm::ICmpInst::ICMP_SLE : llvm::ICmpInst::ICMP_ULE;
                if (!isInclusive)
                    rangeEndCheckInst = (isSigned) ? llvm::ICmpInst::ICMP_SLT : llvm::ICmpInst::ICMP_ULT;
                const auto rangeEndCheck = llvmState.Builder->CreateICmp(rangeEndCheckInst, value,
                                                                         endValue,
                                                                         "range_end_check");

                const auto inRange = llvmState.Builder->CreateAnd(greaterEqual, rangeEndCheck, "in_range_check");

                llvm::BasicBlock *inRangeBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "inRange", function);
                llvm::BasicBlock *notInRangeBlock = llvm::BasicBlock::Create(
                    *llvmState.TheContext, "notInRange", function);

                llvmState.Builder->CreateCondBr(inRange, inRangeBlock, notInRangeBlock);

                // In range block
                llvmState.Builder->SetInsertPoint(inRangeBlock);
                const auto tmpResult = codegen_base(expression.get(), llvmState);
                if (result != nullptr)
                    createMemCpy(llvmState, result, tmpResult, resultType);
                llvmState.Builder->CreateBr(endBlock);

                // Not in range block
                llvmState.Builder->SetInsertPoint(notInRangeBlock);
            }
        }
        llvmState.Builder->CreateBr(defaultStep2Block);
        llvmState.Builder->SetInsertPoint(defaultStep2Block);

        for (const auto &[selectorNode, expression]: node->matchCases()) {
            if (selectorNode.at(0)->expressionToken().lexical() == "_") {
                const auto tmpResult = codegen_base(expression.get(), llvmState);
                if (result != nullptr)
                    createMemCpy(llvmState, result, tmpResult, resultType);
            }
        }
        llvmState.Builder->CreateBr(endBlock);

        llvmState.Builder->SetInsertPoint(endBlock);

        return result;
    }

    llvm::Value *codegen_binexpr(ast::BinaryOperator op, llvm::Value *lhs, llvm::Value *rhs,
                                 LLVMBackendState &llvmState) {
        if (lhs) {
            assert(lhs->getType() == rhs->getType() && "both operands of a binary expression have to be the same type");
        }
        switch (op) {
            case ast::BinaryOperator::ADD:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateAdd(lhs, rhs, "addtmp");
                } else if (lhs->getType()->isPointerTy() && rhs->getType()->isPointerTy()) {
                    const auto lhsCast = llvmState.Builder->CreatePtrToInt(
                        lhs, llvm::Type::getInt64Ty(*llvmState.TheContext),
                        "ptrtoint_lhs");
                    const auto rhsCast = llvmState.Builder->CreatePtrToInt(
                        rhs, llvm::Type::getInt64Ty(*llvmState.TheContext),
                        "ptrtoint_rhs");
                    const auto added = llvmState.Builder->CreateAdd(lhsCast, rhsCast, "addtmp");
                    return llvmState.Builder->CreateIntToPtr(added, lhs->getType(), "inttoptr");
                } else if (lhs->getType()->isFloatingPointTy() && rhs->getType()->isFloatingPointTy()) {
                    return llvmState.Builder->CreateFAdd(lhs, rhs, "faddtmp");
                }
                break;
            case ast::BinaryOperator::SUB:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateSub(lhs, rhs, "subtmp");
                } else if (lhs->getType()->isFloatingPointTy() && rhs->getType()->isFloatingPointTy()) {
                    return llvmState.Builder->CreateFSub(lhs, rhs, "fsubtmp");
                }
                break;
            case ast::BinaryOperator::MUL:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateMul(lhs, rhs, "multmp");
                } else if (lhs->getType()->isFloatingPointTy() && rhs->getType()->isFloatingPointTy()) {
                    return llvmState.Builder->CreateFMul(lhs, rhs, "fmultmp");
                }
                break;
            case ast::BinaryOperator::DIV:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateSDiv(lhs, rhs, "divtmp");
                } else if (lhs->getType()->isFloatingPointTy() && rhs->getType()->isFloatingPointTy()) {
                    return llvmState.Builder->CreateFDiv(lhs, rhs, "fdivtmp");
                }
                break;
            case ast::BinaryOperator::MOD:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateSRem(lhs, rhs, "modtmp");
                }
                break;
            case ast::BinaryOperator::AND:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateAnd(lhs, rhs, "andtmp");
                }
                break;
            case ast::BinaryOperator::OR:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateOr(lhs, rhs, "ortmp");
                }
                break;
            case ast::BinaryOperator::XOR:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateXor(lhs, rhs, "xortmp");
                }
                break;
            case ast::BinaryOperator::LEFT_SHIFT:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateShl(lhs, rhs, "shltmp");
                }
                break;
            case ast::BinaryOperator::RIGHT_SHIFT:
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateAShr(lhs, rhs, "shrtmp");
                }
                break;
            case ast::BinaryOperator::NOT:
                if (rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateNot(rhs, "nottmp");
                }
                break;
            case ast::BinaryOperator::UNARY_MINUS:
                if (rhs->getType()->isIntegerTy()) {
                    return llvmState.Builder->CreateNeg(rhs, "negtmp");
                }
                if (rhs->getType()->isFloatingPointTy()) {
                    return llvmState.Builder->CreateFNeg(rhs, "fnegtmp");
                }
                break;
            case ast::BinaryOperator::INC:
                if (rhs->getType()->isIntegerTy()) {
                    const auto value = llvmState.Builder->CreateAdd(rhs, llvm::ConstantInt::get(rhs->getType(), 1),
                                                                    "inctmp");
                    return llvmState.Builder->CreateStore(value, getLoadStorePointerOperand(rhs));
                }
                break;
            case ast::BinaryOperator::DEC:
                if (rhs->getType()->isIntegerTy()) {
                    const auto value = llvmState.Builder->
                            CreateAdd(rhs, llvm::ConstantInt::get(rhs->getType(), -1), "dectmp");
                    return llvmState.Builder->CreateStore(value, getLoadStorePointerOperand(rhs));
                }
                break;
            default:
                assert(false && "Unsupported binary operator");
        }
        assert(false && "Type mismatch in binary expression");
    }

    static ast::BinaryOperator convert_op(const ast::BinaryAssignmentOperator op) {
        switch (op) {
            case ast::BinaryAssignmentOperator::ADD:
                return ast::BinaryOperator::ADD;
            case ast::BinaryAssignmentOperator::SUB:
                return ast::BinaryOperator::SUB;
            case ast::BinaryAssignmentOperator::MUL:
                return ast::BinaryOperator::MUL;
            case ast::BinaryAssignmentOperator::DIV:
                return ast::BinaryOperator::DIV;
            case ast::BinaryAssignmentOperator::MOD:
                return ast::BinaryOperator::MOD;
            case ast::BinaryAssignmentOperator::AND:
                return ast::BinaryOperator::AND;
            case ast::BinaryAssignmentOperator::OR:
                return ast::BinaryOperator::OR;
            case ast::BinaryAssignmentOperator::XOR:
                return ast::BinaryOperator::XOR;
            case ast::BinaryAssignmentOperator::LEFT_SHIFT:
                return ast::BinaryOperator::LEFT_SHIFT;
            case ast::BinaryAssignmentOperator::RIGHT_SHIFT:
                return ast::BinaryOperator::RIGHT_SHIFT;
            default:
                assert(false && "Unsupported binary operator");
        }
    }

    llvm::Value *codegen(ast::BinaryAssignmentExpression *node, LLVMBackendState &llvmState) {
        const auto lhs = codegen_base(node->lhs().value(), llvmState);
        const auto rhs = codegen_base(node->rhs(), llvmState);

        const auto binaryOperation = codegen_binexpr(convert_op(node->binoperator()), lhs, rhs, llvmState);

        return llvmState.Builder->CreateStore(binaryOperation, getLoadStorePointerOperand(lhs));
    }

    llvm::Value *codegen(const ast::FieldAssignment *node, LLVMBackendState &llvmState) {
        const auto type = std::dynamic_pointer_cast<types::StructType>(node->structType().value());
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
        const auto value = codegen_base(node->expression(), llvmState);
        const auto element = codegen_base(node->accessNode(), llvmState);
        const auto elementPointer = getLoadStorePointerOperand(element);


        if (node->accessNode()->expressionType().value()->typeKind() == types::TypeKind::STRUCT
            or node->accessNode()->expressionType().value()->typeKind() == types::TypeKind::SLICE) {
            const auto fieldtype = resolveLlvmType(node->accessNode()->expressionType().value(), llvmState);
            const size_t size = DL.getTypeAllocSize(fieldtype);
            llvmState.Builder->CreateMemCpy(elementPointer,
                                            llvm::MaybeAlign(),
                                            value,
                                            llvm::MaybeAlign(),
                                            size);
        } else {
            llvmState.Builder->CreateStore(value, elementPointer);
        }

        return value;
    }


    llvm::Value *codegen(const ast::FieldAccess *node, LLVMBackendState &llvmState) {
        const auto fieldName = node->fieldName().lexical();
        const auto name = node->accessNode()->expressionToken().lexical() + "_" + fieldName;
        std::shared_ptr<types::StructType> recordType;
        assert(node->structType() && "Struct type is null in field access");
        if (const auto refType = std::dynamic_pointer_cast<types::ReferenceType>(node->structType().value())) {
            if (const auto structType = std::dynamic_pointer_cast<types::StructType>(refType->baseType())) {
                recordType = structType;
            } else {
                assert(false && "Expected struct type in field access");
            }
        } else {
            recordType = std::dynamic_pointer_cast<types::StructType>(node->structType().value());
        }
        const auto type = resolveLlvmType(recordType, llvmState);
        const auto structValue = codegen_base(node->accessNode(), llvmState);
        const auto structPointer = (!structValue->getType()->isPointerTy())
                                       ? getLoadStorePointerOperand(structValue)
                                       : structValue;

        const auto index = recordType->getFieldIndexByName(fieldName);
        const auto field = recordType->field(fieldName);

        const auto arrayValue = llvmState.Builder->CreateStructGEP(type, structPointer, index, fieldName);
        return llvmState.Builder->CreateLoad(resolveLlvmType(field->type, llvmState), arrayValue, name);
    }

    llvm::Value *codegen_struct_init(const ast::StructInitialization *node,
                                     const std::shared_ptr<types::StructType> &type,
                                     LLVMBackendState &llvmState) {
        bool isConstantInitialisation = true;
        const auto structType = resolveLlvmType(node->expressionType().value(), llvmState);

        std::vector<llvm::Constant *> fields;
        std::vector<llvm::Value *> values;
        for (const auto &interface: type->interfaces()) {
            const auto llvmInterfaceType = resolveLlvmType(interface, llvmState);
            const auto vtableName = node->expressionType().value()->linkageName() + "_" + interface->linkageName() +
                                    "_vtable";

            const auto interfaceVTable = llvmState.TheModule->getGlobalVariable(vtableName, true);
            assert(
                llvmInterfaceType != nullptr && "Failed to resolve LLVM type for interface in struct initialization");
            assert(interfaceVTable != nullptr && "Interface vtable not found in module for struct initialization");
            fields.push_back(interfaceVTable);
        }
        for (const auto &[name, value]: node->fields()) {
            auto llvmValue = codegen_base(value.get(), llvmState);
            values.push_back(llvmValue);


            if (!llvm::isa<llvm::Constant>(llvmValue)) {
                isConstantInitialisation = false;
            } else {
                fields.push_back(llvm::cast<llvm::Constant>(llvmValue));
            }
        }
        if (isConstantInitialisation) {
            const llvm::ArrayRef<llvm::Constant *> tmp{fields};
            llvm::Constant *structDef = llvm::ConstantStruct::get(llvm::cast<llvm::StructType>(structType), tmp);
            auto *structValue = new llvm::GlobalVariable(*llvmState.TheModule,
                                                         structType,
                                                         true,
                                                         llvm::GlobalValue::PrivateLinkage,
                                                         structDef,
                                                         node->expressionToken().lexical()
            );
            return structValue;
        }
        const auto val = llvmState.Builder->CreateAlloca(structType);
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
        const size_t offset = type->interfaces().size();
        for (size_t i = 0; i < values.size(); i++) {
            const auto [visibility,fieldType, fieldName] = type->fields()[offset + i];
            const auto elementPointer =
                    llvmState.Builder->CreateStructGEP(structType, val, i, fieldName);
            const auto llvmFieldType = resolveLlvmType(fieldType, llvmState);
            const auto alignment = DL.getPrefTypeAlign(llvmFieldType);
            if (fieldType->typeKind() == types::TypeKind::STRUCT or fieldType->typeKind() == types::TypeKind::SLICE) {
                const auto value = (values[i]->getType()->isPointerTy())
                                       ? values[i]
                                       : getLoadStorePointerOperand(values[i]);

                const size_t size = DL.getTypeAllocSize(llvmFieldType);
                llvmState.Builder->CreateMemCpy(elementPointer,
                                                llvm::MaybeAlign(),
                                                value,
                                                llvm::MaybeAlign(),
                                                size);
            } else {
                llvmState.Builder->CreateAlignedStore(values[i], elementPointer, alignment);
            }
        }
        return val;
    }

    llvm::Value *codegen_struct_union_init(const ast::StructInitialization *node,
                                           const std::shared_ptr<types::UnionType> &type,
                                           LLVMBackendState &llvmState) {
        bool isConstantInitialisation = true;
        const auto structType = resolveLlvmType(node->expressionType().value(), llvmState);
        auto variantType = type->getVariant(node->expressionToken().lexical()).value();
        const auto variantIndex = type->getVariantIndex(node->expressionToken().lexical());

        std::vector<llvm::Constant *> fields;
        std::vector<llvm::Value *> values;

        for (const auto &[name, value]: node->fields()) {
            auto llvmValue = codegen_base(value.get(), llvmState);
            values.push_back(llvmValue);


            if (!llvm::isa<llvm::Constant>(llvmValue)) {
                isConstantInitialisation = false;
            } else {
                fields.push_back(llvm::cast<llvm::Constant>(llvmValue));
            }
        }
        // if (isConstantInitialisation) {
        //     const llvm::ArrayRef<llvm::Constant *> tmp{fields};
        //     llvm::Constant *structDef = llvm::ConstantStruct::get(llvm::cast<llvm::StructType>(structType), tmp);
        //     auto *structValue = new llvm::GlobalVariable(*llvmState.TheModule,
        //                                                  structType,
        //                                                  true,
        //                                                  llvm::GlobalValue::PrivateLinkage,
        //                                                  structDef,
        //                                                  node->expressionToken().lexical()
        //     );
        //     return structValue;
        // }
        const auto val = llvmState.Builder->CreateAlloca(structType);
        const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

        llvmState.Builder->CreateStore(llvmState.Builder->getInt32(variantIndex), val);

        size_t offset = 4;
        for (size_t i = 0; i < values.size(); i++) {
            const auto [visibility,fieldType, fieldName] = variantType.fields[i];
            const auto elementPointer =
                    llvmState.Builder->CreateConstGEP1_32(llvmState.Builder->getInt8Ty(), val, offset, fieldName);
            const auto llvmFieldType = resolveLlvmType(fieldType, llvmState);
            offset += DL.getTypeAllocSize(llvmFieldType);
            const auto alignment = DL.getPrefTypeAlign(llvmFieldType);
            if (fieldType->typeKind() == types::TypeKind::STRUCT or fieldType->typeKind() == types::TypeKind::SLICE) {
                const auto value = (values[i]->getType()->isPointerTy())
                                       ? values[i]
                                       : getLoadStorePointerOperand(values[i]);

                const size_t size = DL.getTypeAllocSize(llvmFieldType);
                llvmState.Builder->CreateMemCpy(elementPointer,
                                                llvm::MaybeAlign(),
                                                value,
                                                llvm::MaybeAlign(),
                                                size);
            } else {
                llvmState.Builder->CreateAlignedStore(values[i], elementPointer, alignment);
            }
        }
        return val;
    }

    llvm::Value *codegen(const ast::StructInitialization *node, LLVMBackendState &llvmState) {
        if (const auto type = std::dynamic_pointer_cast<types::StructType>(node->expressionType().value())) {
            return codegen_struct_init(node, type, llvmState);
        }
        if (const auto unionType = std::dynamic_pointer_cast<types::UnionType>(node->expressionType().value())) {
            return codegen_struct_union_init(node, unionType, llvmState);
        }
        assert(false && "unsupported type for struct initialization!");
        return nullptr;
    }

    llvm::Value *codegen(const ast::TypeCast *node, LLVMBackendState &llvmState) {
        const auto value = codegen_base(node->value(), llvmState);
        if (!value) {
            assert(false && "Unknown type");
        }
        assert(node->expressionType().has_value() && "Type cast node has no target type");
        const auto targetType = resolveLlvmType(node->expressionType().value(), llvmState);
        if (!targetType) {
            assert(false && "Unknown target type");
        }
        if (value->getType() == targetType) {
            return value; // No cast needed
        }
        if (targetType->isIntegerTy()) {
            const auto isSigned = std::dynamic_pointer_cast<types::IntegerType>(node->expressionType().value())->
                    isSigned();
            if (value->getType()->isFloatingPointTy()) {
                if (isSigned)
                    return llvmState.Builder->CreateFPToSI(value, targetType, "float_to_int_cast");
                else
                    return llvmState.Builder->CreateFPToUI(value, targetType, "float_to_int_cast");
            }


            return llvmState.Builder->CreateIntCast(value, targetType, isSigned, "int_cast");
        }
        if (targetType->isFloatingPointTy()) {
            if (value->getType()->isIntegerTy()) {
                return llvmState.Builder->CreateSIToFP(value, targetType, "int_to_float_cast");
            }
            return llvmState.Builder->CreateFPCast(value, targetType, "float_cast");
        }
        if (targetType->isArrayTy() && value->getType()->isPointerTy()) {
            return value;
        }
        if (targetType->isPointerTy() && value->getType()->isIntegerTy()) {
            return llvmState.Builder->CreateIntToPtr(value, targetType, "int_to_ptr_cast");
        }

        assert(false && "Unsupported type cast");
        return nullptr; // Placeholder
    }

    std::shared_ptr<types::VariableType> resolveBaseType(const std::shared_ptr<types::VariableType> &type) {
        if (const auto &arrayType = std::dynamic_pointer_cast<types::ArrayType>(type)) {
            return arrayType->baseType();
        }
        if (const auto &ptrType = std::dynamic_pointer_cast<types::PointerType>(type)) {
            return ptrType->baseType();
        }
        assert(false && "Type is not an array or pointer");
        return nullptr;
    }


    static void generateRangeCheck(const Token &location, llvm::Value *indexValue, llvm::Value *arrayLength,
                                   LLVMBackendState &llvmState) {
        const auto indexType = indexValue->getType();
        const auto lengthType = arrayLength->getType();
        const auto targetType = llvm::Type::getInt64Ty(*llvmState.TheContext);
        if (indexType != targetType) {
            indexValue = llvmState.Builder->CreateIntCast(indexValue, targetType, false, "index_cast");
        }
        if (lengthType != targetType) {
            arrayLength = llvmState.Builder->CreateIntCast(arrayLength, targetType, false, "length_cast");
        }
        const auto errorFunction = llvmState.TheModule->getFunction("core::utils::panic(*u8)");
        if (!errorFunction) {
            for (auto &func: llvmState.TheModule->functions()) {
                std::cerr << "Available function: " << func.getName().str() << "\n";
            }
            std::cerr << "Bounds check function not found" << std::endl;
            return;
        }
        const auto msg = parser::ParserMessasge{
            .outputType = parser::OutputType::ERROR,
            .token = location,
            .message = "Index out of bounds"
        };
        std::stringstream sstream;
        msg.msg(sstream, false, false);
        const auto msgValue = getOrCreateGlobalString(llvmState, sstream.str(), "");
        const auto inBoundsBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "inBounds",
                                                            llvmState.Builder->GetInsertBlock()->getParent());
        const auto outBoundsBlock = llvm::BasicBlock::Create(*llvmState.TheContext, "outBounds",
                                                             llvmState.Builder->GetInsertBlock()->getParent());
        llvmState.Builder->CreateCondBr(
            llvmState.Builder->CreateICmpUGE(indexValue, arrayLength),
            outBoundsBlock, inBoundsBlock

        );
        llvmState.Builder->SetInsertPoint(outBoundsBlock);
        llvmState.Builder->CreateCall(errorFunction, {msgValue});
        llvmState.Builder->CreateUnreachable();
        llvmState.Builder->SetInsertPoint(inBoundsBlock);
    }

    llvm::Value *codegen(const ast::ArrayAssignment *node, LLVMBackendState &llvmState) {
        const auto baseType = node->arrayType();
        assert(baseType && "Array type is null in array assignment");
        auto arrayPtr = codegen_base(node->accessNode(), llvmState);

        auto arrayLLVMType = resolveLlvmType(baseType, llvmState);
        auto indexValue = codegen_base(node->index(), llvmState);
        if (!indexValue) {
            assert(false && "Failed to generate index value for array access");
            return nullptr;
        }
        if (!indexValue->getType()->isIntegerTy()) {
            assert(false && "Array index is not an integer");
            return nullptr;
        }
        std::vector<llvm::Value *> indices;
        if (baseType->typeKind() == types::TypeKind::ARRAY) {
            indices.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext), 0));
        }

        if (indexValue->getType() != llvm::Type::getInt32Ty(*llvmState.TheContext)) {
            indexValue = llvmState.Builder->CreateIntCast(indexValue, llvm::Type::getInt32Ty(*llvmState.TheContext),
                                                          true, "array_index_cast");
        }
        indices.push_back(indexValue);
        const auto valueToStore = codegen_base(node->value(), llvmState);
        if (!valueToStore) {
            assert(false && "Failed to generate value for array assignment");
            return nullptr;
        }
        llvm::Value *elementPtr;
        llvm::Value *arrayLength = nullptr;
        std::shared_ptr<types::VariableType> elementType;


        if (baseType->typeKind() == types::TypeKind::ARRAY) {
            auto arrayType = std::dynamic_pointer_cast<types::ArrayType>(baseType);
            elementType = arrayType->baseType();
            elementPtr = llvmState.Builder->CreateGEP(arrayLLVMType, arrayPtr, indices, "elem_ptr");
            arrayLength = llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext),
                                                 arrayType->size());
        } else if (auto sliceType = std::dynamic_pointer_cast<types::SliceType>(baseType)) {
            const auto dataField = sliceType->field("data");
            if (const auto arrayDataPtrType = std::dynamic_pointer_cast<types::PointerType>(dataField->type)) {
                elementType = arrayDataPtrType->baseType();
                arrayLLVMType = resolveLlvmType(elementType, llvmState);
            }
            size_t index = sliceType->getFieldIndexByName("data");
            auto originalPtr = arrayPtr;

            arrayPtr = llvmState.Builder->CreateStructGEP(resolveLlvmType(sliceType, llvmState), arrayPtr, index,
                                                          "slice_data_ptr");
            arrayPtr = llvmState.Builder->CreateLoad(resolveLlvmType(dataField->type, llvmState), arrayPtr, "data");

            index = sliceType->getFieldIndexByName("length");
            arrayLength = llvmState.Builder->CreateStructGEP(resolveLlvmType(sliceType, llvmState), originalPtr, index,
                                                             "slice_length");
            arrayLength = llvmState.Builder->CreateLoad(resolveLlvmType(sliceType->field("length")->type, llvmState),
                                                        arrayLength, "length");
            elementPtr = llvmState.Builder->CreateGEP(arrayLLVMType, arrayPtr, indices, "elem_ptr");
        } else {
            const auto ptrType = std::dynamic_pointer_cast<types::PointerType>(baseType);
            if (!ptrType) {
                assert(false && "Array assignment base type is not a pointer");
            }
            elementType = ptrType->baseType();
            const auto type = resolveLlvmType(ptrType->baseType(), llvmState);
            elementPtr = llvmState.Builder->CreateGEP(type, arrayPtr, indices, "elem_ptr");
        }
        if (arrayLength) {
            generateRangeCheck(node->expressionToken(), indexValue, arrayLength, llvmState);
        }

        if (const auto structType = std::dynamic_pointer_cast<types::StructType>(elementType)) {
            const auto type = resolveLlvmType(structType, llvmState);
            createMemCpy(llvmState, elementPtr, valueToStore, type);
        } else {
            llvmState.Builder->CreateStore(valueToStore, elementPtr);
        }
        return valueToStore;
    }

    llvm::Value *codegen(const ast::ArrayRepeatInitializer *node, LLVMBackendState &llvmState) {
        const auto elementValue = codegen_base(node->value(), llvmState);
        if (!elementValue) {
            assert(false && "Failed to generate element value for array repeat initializer");
            return nullptr;
        }
        if (!llvm::isa<llvm::Constant>(elementValue)) {
            assert(false && "Array repeat initializer element is not a constant");
            return nullptr;
        }
        const auto repeatCountValue = codegen_base(node->count(), llvmState);
        if (!repeatCountValue) {
            assert(false && "Failed to generate repeat count value for array repeat initializer");
            return nullptr;
        }
        if (!llvm::isa<llvm::ConstantInt>(repeatCountValue)) {
            assert(false && "Array repeat initializer count is not a constant integer");
            return nullptr;
        }
        const auto repeatCount = llvm::cast<llvm::ConstantInt>(repeatCountValue)->getZExtValue();
        std::vector<llvm::Constant *> elements;
        for (size_t i = 0; i < repeatCount; i++) {
            elements.push_back(llvm::cast<llvm::Constant>(elementValue));
        }
        const auto firstElemType = elements[0]->getType();
        const auto arrayType = llvm::ArrayType::get(firstElemType, elements.size());
        const auto arrayConstant = llvm::ConstantArray::get(arrayType, elements);
        const auto hash = std::hash<std::string>{}(node->expressionToken().lexical());
        const std::string arrayName = "array." + std::to_string(hash);
        const auto arrayVar = new llvm::GlobalVariable(
            *llvmState.TheModule,
            arrayType,
            true,
            llvm::GlobalValue::PrivateLinkage,
            arrayConstant,
            arrayName
        );
        return arrayVar;
    }

    llvm::Value *codegen(const ast::ArrayInitializer *node, LLVMBackendState &llvmState) {
        if (node->elements().empty()) {
            return llvm::Constant::getNullValue(llvm::ArrayType::get(
                llvm::Type::getInt8Ty(*llvmState.TheContext), 0));
        } else {
            std::vector<llvm::Constant *> elements;
            for (auto &element: node->elements()) {
                const auto elemValue = codegen_base(element.get(), llvmState);
                if (!elemValue) {
                    assert(false && "Failed to generate element value for array initializer");
                    return nullptr;
                }
                if (auto constElem = llvm::dyn_cast<llvm::Constant>(elemValue)) {
                    elements.push_back(constElem);
                } else {
                    assert(false && "Array initializer element is not a constant");
                    return nullptr;
                }
            }
            const auto firstElemType = elements[0]->getType();
            for (const auto &elem: elements) {
                if (elem->getType() != firstElemType) {
                    assert(false && "Array initializer elements have different types");
                    return nullptr;
                }
            }
            const auto arrayType = llvm::ArrayType::get(firstElemType, elements.size());
            const auto arrayConstant = llvm::ConstantArray::get(arrayType, elements);
            const auto hash = std::hash<std::string>{}(node->expressionToken().lexical());
            const std::string arrayName = "array." + std::to_string(hash);
            const auto arrayVar = new llvm::GlobalVariable(
                *llvmState.TheModule,
                arrayType,
                true,
                llvm::GlobalValue::PrivateLinkage,
                arrayConstant,
                arrayName
            );
            return arrayVar;
        }
    }


    llvm::Value *codegen(const ast::ArrayAccess *node, LLVMBackendState &llvmState) {
        const auto baseType = node->arrayType().value();
        auto arrayType = resolveLlvmType(baseType, llvmState);
        const auto elementType = resolveLlvmType(node->expressionType().value(), llvmState);
        auto indexValue = codegen_base(node->index(), llvmState);
        if (!indexValue) {
            assert(false && "Failed to generate index value for array access");
            return nullptr;
        }
        if (!indexValue->getType()->isIntegerTy()) {
            assert(false && "Array index is not an integer");
            return nullptr;
        }
        auto arrayPtr = codegen_base(node->accessExpression(), llvmState);
        std::vector<llvm::Value *> indices;
        llvm::Value *arrayLength = nullptr;
        if (baseType->typeKind() == types::TypeKind::ARRAY) {
            indices.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext), 0));
            arrayLength = llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext),
                                                 std::dynamic_pointer_cast<types::ArrayType>(baseType)->size());
        } else if (auto ptrType = std::dynamic_pointer_cast<types::PointerType>(baseType)) {
            arrayType = resolveLlvmType(ptrType->baseType(), llvmState);
        } else if (auto sliceType = std::dynamic_pointer_cast<types::SliceType>(baseType)) {
            const auto dataField = sliceType->field("data");
            if (const auto arrayDataPtrType = std::dynamic_pointer_cast<types::PointerType>(dataField->type)) {
                arrayType = resolveLlvmType(arrayDataPtrType->baseType(), llvmState);
            }
            size_t index = sliceType->getFieldIndexByName("data");
            if (!arrayPtr->getType()->isPointerTy()) {
                arrayPtr = llvm::getLoadStorePointerOperand(arrayPtr);
            }
            auto originalPtr = arrayPtr;

            arrayPtr = llvmState.Builder->CreateStructGEP(resolveLlvmType(sliceType, llvmState), arrayPtr, index,
                                                          "slice_data_ptr");
            arrayPtr = llvmState.Builder->CreateLoad(resolveLlvmType(dataField->type, llvmState), arrayPtr, "data");

            index = sliceType->getFieldIndexByName("length");
            arrayLength = llvmState.Builder->CreateStructGEP(resolveLlvmType(sliceType, llvmState), originalPtr, index,
                                                             "slice_length");
            arrayLength = llvmState.Builder->CreateLoad(resolveLlvmType(sliceType->field("length")->type, llvmState),
                                                        arrayLength, "length");
        }
        if (arrayLength) {
            generateRangeCheck(node->expressionToken(), indexValue, arrayLength, llvmState);
        }
        if (indexValue->getType() != llvm::Type::getInt32Ty(*llvmState.TheContext)) {
            indexValue = llvmState.Builder->CreateIntCast(indexValue, llvm::Type::getInt32Ty(*llvmState.TheContext),
                                                          true, "array_index_cast");
        }
        indices.push_back(indexValue);


        const auto elementPtr = llvmState.Builder->CreateGEP(arrayType, arrayPtr, indices, "elem_ptr");
        const auto loadedValue = llvmState.Builder->CreateLoad(elementType,
                                                               elementPtr,
                                                               "array_elem");
        return loadedValue;
    }

    llvm::Value *codegen(ast::BreakStatement *, LLVMBackendState &llvmState) {
        llvmState.currentBreakBlock.BlockUsed = true;
        assert(llvmState.currentBreakBlock.afterLoop != nullptr &&
            "Break statement used outside of a loop");
        return llvmState.Builder->CreateBr(llvmState.currentBreakBlock.afterLoop);
    }

    llvm::Value *codegen(const ast::ContinueStatement *, LLVMBackendState &llvmState) {
        llvmState.currentBreakBlock.BlockUsed = true;
        assert(llvmState.currentBreakBlock.currentLoop != nullptr &&
            "Continue statement used outside of a loop");
        return llvmState.Builder->CreateBr(llvmState.currentBreakBlock.currentLoop);
    }

    static llvm::Value *codegen_iterator_for(const ast::ForLoop *node, LLVMBackendState &llvmState) {
        llvm::Function *TheFunction = llvmState.Builder->GetInsertBlock()->getParent();

        llvm::BasicBlock *PreheaderBB = llvmState.Builder->GetInsertBlock();
        llvm::BasicBlock *LoopBB = llvm::BasicBlock::Create(*llvmState.TheContext, "loop", TheFunction);
        llvm::BasicBlock *AfterBB = llvm::BasicBlock::Create(*llvmState.TheContext, "afterloop", TheFunction);

        // Insert an explicit fall through from the current block to the LoopBB.
        llvmState.Builder->CreateBr(LoopBB);

        // Start insertion in LoopBB.
        llvmState.Builder->SetInsertPoint(LoopBB);

        // Create the PHI node to hold the loop variable.
        const auto &varType = node->expressionType();
        if (!varType) {
            assert(false && "Could not determine type of iterator variable in for loop");
            return nullptr;
        }
        const auto llvmVarType = resolveLlvmType(varType.value(), llvmState);
        if (!llvmVarType) {
            assert(false && "Could not resolve LLVM type of iterator variable in for loop");
            return nullptr;
        }

        const auto iteratorType = llvmState.Builder->getInt32Ty();

        llvm::PHINode *Variable = llvmState.Builder->CreatePHI(iteratorType, 2);


        const auto iterableValue = codegen_base(node->range(), llvmState);
        const auto iterableType = node->range()->expressionType();
        if (!iterableValue) {
            assert(false && "Failed to generate iterable value for a for loop");
            return nullptr;
        }
        llvm::Value *endValue;

        auto arrayLLvmType = resolveLlvmType(node->range()->expressionType().value(), llvmState);
        llvm::Type *arrayElementType;


        auto arrayAllocation = llvmState.findVariable(node->range()->expressionToken().lexical());

        if (const auto &arrayType = std::dynamic_pointer_cast<types::ArrayType>(iterableType.value())) {
            const auto arraySize = arrayType->size();
            endValue = llvmState.Builder->getInt32(arraySize);
            arrayElementType = arrayLLvmType->getArrayElementType();
        } else if (const auto sliceType = std::dynamic_pointer_cast<types::SliceType>(iterableType.value())) {
            const auto dataField = sliceType->field("data");
            if (const auto arrayDataPtrType = std::dynamic_pointer_cast<types::PointerType>(dataField->type)) {
                arrayElementType = resolveLlvmType(arrayDataPtrType->baseType(), llvmState);
                arrayLLvmType = arrayElementType;
            } else {
                assert(false && "data field is not a pointer");
                return nullptr;
            }
            const auto sliceLLvmType = resolveLlvmType(sliceType, llvmState);
            const auto dataLLvmType = resolveLlvmType(dataField->type, llvmState);
            size_t index = sliceType->getFieldIndexByName("data");
            arrayAllocation = llvm::getLoadStorePointerOperand(arrayAllocation);
            const auto originalPtr = arrayAllocation;

            arrayAllocation = llvmState.Builder->CreateStructGEP(sliceLLvmType, arrayAllocation, index,
                                                                 "loop_slice_data_ptr");
            arrayAllocation = llvmState.Builder->CreateLoad(dataLLvmType,
                                                            arrayAllocation, "loop_slice_data");

            index = sliceType->getFieldIndexByName("length");
            endValue = llvmState.Builder->CreateStructGEP(sliceLLvmType, originalPtr, index,
                                                          "loop_slice_length");
            endValue = llvmState.Builder->CreateLoad(resolveLlvmType(sliceType->field("length")->type, llvmState),
                                                     endValue, "loop_slice_length");
        } else {
            assert(false && "Iterable in for loop is not an array");
            return nullptr;
        }

        llvm::Value *startValue = llvmState.Builder->getInt32(0);

        // load array value

        if (startValue->getType() != iteratorType) {
            startValue = llvmState.Builder->CreateIntCast(startValue, iteratorType, true, "for_start_cast");
        } {
            std::vector<llvm::Value *> indices;
            if (iterableType.value()->typeKind() == types::TypeKind::ARRAY) {
                const auto zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext), 0);
                indices.push_back(zero);
            }
            indices.push_back(Variable);
            const auto elementPtr = llvmState.Builder->CreateGEP(arrayLLvmType, arrayAllocation, indices,
                                                                 "elem_ptr");
            llvm::Value *loadedValue = llvmState.Builder->CreateLoad(
                arrayElementType,
                elementPtr,
                "array_elem");

            if (node->isConstant()) {
                llvmState.addNamedValue(node->iteratorToken().lexical(), loadedValue);
            } else {
                assert(false && "Non-constant iterator variable in for loop is not supported");
            }
        }

        const auto oldCurrentLoop = llvmState.currentBreakBlock.currentLoop;
        const auto oldAfterLoop = llvmState.currentBreakBlock.afterLoop;
        llvmState.currentBreakBlock.currentLoop = LoopBB;
        llvmState.currentBreakBlock.afterLoop = AfterBB;
        llvmState.currentBreakBlock.BlockUsed = false;
        // Generate the loop body.
        llvmState.Builder->SetInsertPoint(LoopBB);
        codegen(node->block(), llvmState);
        llvmState.currentBreakBlock.currentLoop = oldCurrentLoop;
        llvmState.currentBreakBlock.afterLoop = oldAfterLoop;
        // Step: increment the loop variable.
        const auto stepValue = llvm::ConstantInt::get(iteratorType, 1);
        const auto nextVar = llvmState.Builder->CreateAdd(Variable, stepValue, "nextvar");

        Variable->addIncoming(startValue, PreheaderBB);

        // Compute the end condition.
        if (!endValue) {
            assert(false && "Failed to generate end value for the for loop");
            return nullptr;
        }
        if (endValue->getType() != iteratorType) {
            endValue = llvmState.Builder->CreateIntCast(endValue, iteratorType, true, "for_end_cast");
        }
        llvm::Value *endCond = llvmState.Builder->CreateICmpSLT(nextVar, endValue, "loopcond");

        llvm::BasicBlock *loopEndBB = llvmState.Builder->GetInsertBlock();

        // Create the "after loop" block and insert it.
        llvmState.Builder->CreateCondBr(endCond, LoopBB, AfterBB);
        llvmState.Builder->SetInsertPoint(AfterBB);

        // Add the incoming value for the PHI node from the backedge.
        Variable->addIncoming(nextVar, loopEndBB);
        return llvm::Constant::getNullValue(llvm::Type::getInt32Ty(*llvmState.TheContext));
    }

    llvm::Value *codegen_range_for(const ast::ForLoop *node, LLVMBackendState &llvmState) {
        llvm::Function *TheFunction = llvmState.Builder->GetInsertBlock()->getParent();

        auto *LoopCondBB = llvm::BasicBlock::Create(*llvmState.TheContext, "for.header", TheFunction);
        auto *LoopBodyBB = llvm::BasicBlock::Create(*llvmState.TheContext, "body", TheFunction);
        auto *LoopIncBB = llvm::BasicBlock::Create(*llvmState.TheContext, "latch", TheFunction);
        auto *AfterBB =
                llvm::BasicBlock::Create(*llvmState.TheContext, "afterloop", TheFunction);


        // Create the PHI node to hold the loop variable.
        const auto &varType = node->expressionType();
        if (!varType) {
            assert(false && "Could not determine type of iterator variable in for loop");
            return nullptr;
        }
        const auto llvmVarType = resolveLlvmType(varType.value(), llvmState);
        if (!llvmVarType) {
            assert(false && "Could not resolve LLVM type of iterator variable in for loop");
            return nullptr;
        }
        const auto range = dynamic_cast<ast::RangeExpression *>(node->range());

        auto startValue = codegen_base(range->start(), llvmState);


        if (!startValue) {
            assert(false && "Failed to generate start value for the for loop");
            return nullptr;
        }


        if (startValue->getType() != llvmVarType) {
            startValue = llvmState.Builder->CreateIntCast(startValue, llvmVarType, true, "for_start_cast");
        }
        const auto iterator = node->iteratorToken().lexical();
        const auto iteratorVar = llvmState.Builder->CreateAlloca(llvmVarType, nullptr, iterator);
        llvmState.addNamedValue(iterator, iteratorVar);
        llvmState.Builder->CreateStore(startValue, iteratorVar);


        llvmState.Builder->CreateBr(LoopCondBB);

        // Start insertion in LoopBB.
        llvmState.Builder->SetInsertPoint(LoopCondBB);


        // Compute the end condition.
        auto endValue = codegen_base(range->end(), llvmState);
        if (!endValue) {
            assert(false && "Failed to generate end value for the for loop");
            return nullptr;
        }
        if (endValue->getType() != llvmVarType) {
            endValue = llvmState.Builder->CreateIntCast(endValue, llvmVarType, true, "for_end_cast");
        }
        const auto loadedIterator = llvmState.Builder->CreateLoad(llvmVarType, iteratorVar, "iterator_load");

        llvm::Value *endCond = nullptr;
        if (range->isInclusive()) {
            endCond = llvmState.Builder->CreateICmpSLE(loadedIterator, endValue, "loopcond");
        } else {
            endCond = llvmState.Builder->CreateICmpSLT(loadedIterator, endValue, "loopcond");
        }


        // Create the "after loop" block and insert it.
        llvmState.Builder->CreateCondBr(endCond, LoopBodyBB, AfterBB);

        // Start insertion in LoopBB.


        llvmState.Builder->SetInsertPoint(LoopBodyBB);

        const auto oldCurrentLoop = llvmState.currentBreakBlock.currentLoop;
        const auto oldAfterLoop = llvmState.currentBreakBlock.afterLoop;
        llvmState.currentBreakBlock.currentLoop = LoopIncBB;
        llvmState.currentBreakBlock.afterLoop = AfterBB;
        llvmState.currentBreakBlock.BlockUsed = false;
        // Generate the loop body.

        codegen_base(node->block(), llvmState);
        llvmState.currentBreakBlock.currentLoop = oldCurrentLoop;
        llvmState.currentBreakBlock.afterLoop = oldAfterLoop;

        llvmState.Builder->CreateBr(LoopIncBB);

        llvmState.Builder->SetInsertPoint(LoopIncBB);

        const auto stepValue = llvm::ConstantInt::get(llvmVarType, 1);
        const auto loadForInc = llvmState.Builder->CreateLoad(llvmVarType, iteratorVar, "iterator_load");
        // Add the incoming value for the PHI node from the backedge.
        const auto nextVar = llvmState.Builder->CreateAdd(loadForInc, stepValue, "nextvar");
        llvmState.Builder->CreateStore(nextVar, iteratorVar);

        llvmState.Builder->CreateBr(LoopCondBB);

        llvmState.Builder->SetInsertPoint(AfterBB);


        return llvm::Constant::getNullValue(llvm::Type::getInt32Ty(*llvmState.TheContext));
    }

    llvm::Value *codegen(const ast::ForLoop *node, LLVMBackendState &llvmState) {
        if (dynamic_cast<ast::RangeExpression *>(node->range()))
            return codegen_range_for(node, llvmState);
        return codegen_iterator_for(node, llvmState);
    }

    void setCallArgInfo(ast::ASTNode *node, llvm::CallInst *call, size_t argNum, LLVMBackendState &llvmState) {
        const auto &argType = node->expressionType();

        if (argType.has_value() && (argType.value()->typeKind() == types::TypeKind::STRUCT or argType.value()->
                                    typeKind() == types::TypeKind::SLICE)) {
            const auto llvmArgType = resolveLlvmType(argType.value(), llvmState);

            call->addParamAttr(static_cast<unsigned>(argNum), llvm::Attribute::NoUndef);
            call->addParamAttr(static_cast<unsigned>(argNum),
                               llvm::Attribute::getWithByValType(*llvmState.TheContext, llvmArgType));
        }
    }

    llvm::Value *codegenStructOperatorNodeCall(const ast::OperatorNode *node, LLVMBackendState &llvmState) {
        const auto lhs = codegen_base(node->lhs().value(), llvmState);
        const auto rhs = codegen_base(node->rhs(), llvmState);
        const auto returnTypeKind = node->expressionType().has_value()
                                        ? node->expressionType().value()->typeKind()
                                        : types::TypeKind::VOID;
        const bool isStructReturn = (returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                     types::TypeKind::SLICE);

        const auto opFunction = node->operatorFunction();
        assert(opFunction && "Struct binary expression operator function not found");
        auto function = llvmState.TheModule->getFunction(opFunction.value()->functionName());
        if (!function) {
            function = llvmState.TheModule->getFunction(opFunction.value()->functionSignature());
        }
        // the function might be a struct method
        if (!function) {
            if (const auto funcDef = dynamic_cast<ast::FunctionDefinition *>(opFunction.value())) {
                if (funcDef->isMethod()) {
                    const auto structTypeName = funcDef->parentStruct().value()->rawTypeName();
                    function = llvmState.TheModule->getFunction(
                        structTypeName + "::" + opFunction.value()->functionSignature());
                }
            }
        }

        assert(function && "Struct binary expression operator function not found in module");
        std::vector<llvm::Value *> args;

        llvm::Value *returnAlloca = nullptr;
        if (isStructReturn) {
            const auto llvmReturnType = resolveLlvmType(node->expressionType().value(), llvmState);
            returnAlloca = llvmState.Builder->CreateAlloca(llvmReturnType, nullptr, "struct_return_alloca");
            args.push_back(returnAlloca);
        }
        args.push_back(lhs);
        args.push_back(rhs);
        const auto call = llvmState.Builder->CreateCall(function, args);

        if (isStructReturn) {
            call->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                                        resolveLlvmType(
                                                                            node->expressionType().value(),
                                                                            llvmState)));
            call->addParamAttr(0, llvm::Attribute::Writable);
            call->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            call->addParamAttr(0, llvm::Attribute::NoAlias);

            setCallArgInfo(node->lhs().value(), call, 1, llvmState);
            setCallArgInfo(node->rhs(), call, 2, llvmState);
        } else {
            setCallArgInfo(node->lhs().value(), call, 0, llvmState);
            setCallArgInfo(node->rhs(), call, 1, llvmState);
        }
        if (!function->getReturnType()->isVoidTy())
            return call;
        return returnAlloca;
    }

    llvm::Value *codegen(const ast::Comparisson *node, LLVMBackendState &llvmState) {
        auto lhs = codegen_base(node->lhs().value(), llvmState);
        assert(lhs && "lhs of the comparison is null");
        auto rhs = codegen_base(node->rhs(), llvmState);
        assert(rhs && "rhs of the comparison is null");
        if (node->operatorFunction()) {
            return codegenStructOperatorNodeCall(node, llvmState);
        }
        const auto lhsType = node->lhs().value()->expressionType().value();
        const auto rhsType = node->rhs()->expressionType().value();
        bool isSigned = true;
        if (lhsType->typeKind() == types::TypeKind::INT) {
            isSigned = std::dynamic_pointer_cast<types::IntegerType>(lhsType)->isSigned();
        } else if (rhsType->typeKind() == types::TypeKind::INT) {
            isSigned = std::dynamic_pointer_cast<types::IntegerType>(rhsType)->isSigned();
        }
        llvm::CmpInst::Predicate pred = llvm::CmpInst::ICMP_EQ;
        if (lhs->getType()->isDoubleTy() || lhs->getType()->isFloatTy()) {
            pred = llvm::CmpInst::FCMP_OEQ;
            switch (node->cmpoperator()) {
                case ast::CMPOperator::NOT_EQUALS:
                    pred = llvm::CmpInst::FCMP_ONE;
                    break;
                case ast::CMPOperator::EQUALS:

                    break;
                case ast::CMPOperator::GREATER:
                    pred = llvm::CmpInst::FCMP_OGT;
                    break;
                case ast::CMPOperator::GREATER_EQUAL:
                    pred = llvm::CmpInst::FCMP_OGE;
                    break;
                case ast::CMPOperator::LESS:
                    pred = llvm::CmpInst::FCMP_OLT;
                    break;
                case ast::CMPOperator::LESS_EQUAL:
                    pred = llvm::CmpInst::FCMP_OLE;
                    break;
                default:
                    break;
            }
        } else {
            switch (node->cmpoperator()) {
                case ast::CMPOperator::NOT_EQUALS:
                    pred = llvm::CmpInst::ICMP_NE;
                    break;
                case ast::CMPOperator::EQUALS:

                    break;
                case ast::CMPOperator::GREATER:
                    if (isSigned)
                        pred = llvm::CmpInst::ICMP_SGT;
                    else
                        pred = llvm::CmpInst::ICMP_UGT;
                    break;
                case ast::CMPOperator::GREATER_EQUAL:
                    if (isSigned)
                        pred = llvm::CmpInst::ICMP_SGE;
                    else
                        pred = llvm::CmpInst::ICMP_UGE;
                    break;
                case ast::CMPOperator::LESS:
                    if (isSigned)
                        pred = llvm::CmpInst::ICMP_SLT;
                    else
                        pred = llvm::CmpInst::ICMP_ULT;
                    break;
                case ast::CMPOperator::LESS_EQUAL:
                    if (isSigned)
                        pred = llvm::CmpInst::ICMP_SLE;
                    else
                        pred = llvm::CmpInst::ICMP_ULE;
                    break;
                default:
                    break;
            }
        }


        if (lhsType && rhsType) {
            if (lhsType->name() == rhsType->name() && lhsType->typeKind() == types::TypeKind::INT) {
                if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
                    const unsigned maxBitWith =
                            std::max(lhs->getType()->getIntegerBitWidth(), rhs->getType()->getIntegerBitWidth());
                    if (maxBitWith != lhs->getType()->getIntegerBitWidth()) {
                        lhs = llvmState.Builder->CreateIntCast(
                            lhs, llvm::IntegerType::getIntNTy(*llvmState.TheContext, maxBitWith), true, "lhs_cast");
                    }
                    if (maxBitWith != rhs->getType()->getIntegerBitWidth()) {
                        rhs = llvmState.Builder->CreateIntCast(
                            rhs, llvm::IntegerType::getIntNTy(*llvmState.TheContext, maxBitWith), true, "rhs_cast");
                    }
                }
            }
        }
        return llvmState.Builder->CreateCmp(pred, lhs, rhs);
    }

    llvm::Value *codegen(const ast::LogicalExpression *node, LLVMBackendState &llvmState) {
        const auto lhs = node->lhs();
        const auto rhs = node->rhs();
        switch (node->logical_operator()) {
            case ast::LogicalOperator::AND:
                return llvmState.Builder->CreateLogicalAnd(codegen_base(lhs, llvmState), codegen_base(rhs, llvmState));
            case ast::LogicalOperator::OR:
                return llvmState.Builder->CreateLogicalOr(codegen_base(lhs, llvmState), codegen_base(rhs, llvmState));
            case ast::LogicalOperator::NOT:
                return llvmState.Builder->CreateNot(codegen_base(rhs, llvmState));
            default:
                assert(false && "unknown logical operator");
        }
    }

    llvm::Value *codegen(const ast::WhileLoop *node, LLVMBackendState &llvmState) {
        llvm::Function *TheFunction = llvmState.Builder->GetInsertBlock()->getParent();

        llvm::BasicBlock *CondBB = llvm::BasicBlock::Create(*llvmState.TheContext, "loopcond", TheFunction);
        llvm::BasicBlock *LoopBB = llvm::BasicBlock::Create(*llvmState.TheContext, "loop", TheFunction);
        llvm::BasicBlock *AfterBB = llvm::BasicBlock::Create(*llvmState.TheContext, "afterloop", TheFunction);

        llvmState.Builder->CreateBr(CondBB);

        llvmState.Builder->SetInsertPoint(CondBB);
        auto condition = codegen_base(node->condition(), llvmState);
        if (!condition) {
            assert(false && "Failed to generate condition for while loop");
            return nullptr;
        }
        condition = llvmState.Builder->CreateICmpEQ(condition, llvmState.Builder->getTrue(), "whilecond");

        llvmState.Builder->CreateCondBr(condition, LoopBB, AfterBB);

        llvmState.Builder->SetInsertPoint(LoopBB);
        llvmState.currentBreakBlock.BlockUsed = false;
        const auto oldCurrentLoop = llvmState.currentBreakBlock.currentLoop;
        const auto oldAfterLoop = llvmState.currentBreakBlock.afterLoop;
        llvmState.currentBreakBlock.currentLoop = LoopBB;
        llvmState.currentBreakBlock.afterLoop = AfterBB;

        codegen_base(node->block(), llvmState);
        llvmState.currentBreakBlock.currentLoop = oldCurrentLoop;
        llvmState.currentBreakBlock.afterLoop = oldAfterLoop;
        llvmState.currentBreakBlock.BlockUsed = false;
        llvmState.Builder->CreateBr(CondBB);

        llvmState.Builder->SetInsertPoint(AfterBB);

        return AfterBB;
    }

    llvm::Value *codegen(ast::IfCondition *node, LLVMBackendState &llvmState) {
        auto condition = codegen_base(node->condition(), llvmState);
        llvmState.currentBreakBlock.BlockUsed = false;
        if (!condition) {
            assert(false && "Failed to generate condition for if statement");
            return nullptr;
        }
        condition = llvmState.Builder->CreateICmpEQ(condition, llvmState.Builder->getTrue(), "ifcond");

        llvm::Function *TheFunction = llvmState.Builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *ThenBB = llvm::BasicBlock::Create(*llvmState.TheContext, "then", TheFunction);
        const bool hasElse = node->elseBlock().has_value();
        llvm::BasicBlock *ElseBB = (hasElse) ? llvm::BasicBlock::Create(*llvmState.TheContext, "else") : nullptr;

        llvm::BasicBlock *MergeBB = llvm::BasicBlock::Create(*llvmState.TheContext, "ifcont");

        if (hasElse)
            llvmState.Builder->CreateCondBr(condition, ThenBB, ElseBB);
        else
            llvmState.Builder->CreateCondBr(condition, ThenBB, MergeBB);

        llvmState.Builder->SetInsertPoint(ThenBB);

        codegen_base(node->ifBlock(), llvmState);

        if (!llvmState.currentBreakBlock.BlockUsed)
            llvmState.Builder->CreateBr(MergeBB);


        if (hasElse) {
            TheFunction->insert(TheFunction->end(), ElseBB);
            llvmState.Builder->SetInsertPoint(ElseBB);

            codegen_base(node->elseBlock().value(), llvmState);

            if (!llvmState.currentBreakBlock.BlockUsed)
                llvmState.Builder->CreateBr(MergeBB);
        } else {
            llvmState.currentBreakBlock.BlockUsed = false;
        }


        // Emit merge block.
        TheFunction->insert(TheFunction->end(), MergeBB);
        llvmState.Builder->SetInsertPoint(MergeBB);


        return condition;
    }


    llvm::Value *codegen(const ast::BinaryExpression *node, LLVMBackendState &llvmState) {
        if (node->operatorFunction()) {
            return codegenStructOperatorNodeCall(node, llvmState);
        }
        const auto lhs = (node->lhs().has_value()) ? codegen_base(node->lhs().value(), llvmState) : nullptr;
        const auto rhs = codegen_base(node->rhs(), llvmState);
        return codegen_binexpr(node->binoperator(), lhs, rhs, llvmState);
    }


    llvm::Value *codegen(const ast::VariableAccess *node, LLVMBackendState &llvmState) {
        if (const auto value = llvmState.findVariable(node->expressionToken().lexical(), false)) {
            if (const auto alloca = llvm::dyn_cast<llvm::AllocaInst>(value)) {
                if (alloca->getAllocatedType()->isArrayTy() or alloca->getAllocatedType()->isStructTy()) {
                    return alloca;
                }
                return llvmState.Builder->CreateLoad(alloca->getAllocatedType(), alloca,
                                                     node->expressionToken().lexical());
            }
            return value;
        }
        if (const auto func = llvmState.findFunction(node->expressionToken().lexical())) {
            auto result = llvmState.TheModule->getFunction(func.value()->functionName());
            if (!result) {
                result = llvmState.TheModule->getFunction(func.value()->functionSignature());
            }
            assert(result != nullptr && "Function not found in module");
            return result;
        }
        if (const auto globalVar = llvmState.TheModule->getGlobalVariable(node->expressionToken().lexical())) {
            if (globalVar->getValueType()->isArrayTy() or globalVar->getValueType()->isStructTy())
                return globalVar;
            return llvmState.Builder->CreateLoad(globalVar->getValueType(), globalVar,
                                                 node->expressionToken().lexical());
        }
        std::cerr << "Variable not found: " << node->expressionToken().lexical() << std::endl;
        assert(false && "Variable not found");
        return nullptr;
    }

    llvm::Value *codegen(const ast::VariableAssignment *node, LLVMBackendState &llvmState) {
        const auto alloca = llvmState.findNamedAllocation(node->expressionToken().lexical());
        llvm::Value *allocation = alloca;
        llvm::Type *type;
        if (!allocation) {
            allocation = llvmState.TheModule->getGlobalVariable(node->expressionToken().lexical());
            type = allocation->getType();
        } else {
            type = alloca->getAllocatedType();
        }
        if (!allocation) {
            assert(false && "Variable not declared before assignment");
            return nullptr;
        }

        const auto expressionResult = codegen_base(node->expression(), llvmState);
        if (type->isStructTy()) {
            // we might have to free the value

            const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
            const size_t size = DL.getTypeAllocSize(type);

            llvmState.Builder->CreateMemCpy(allocation,
                                            llvm::MaybeAlign(),
                                            expressionResult,
                                            llvm::MaybeAlign(),
                                            size);
        } else {
            llvmState.Builder->CreateStore(expressionResult, allocation);
        }
        return allocation; // Return the allocation instruction
    }

    llvm::Value *codegen(const ast::VariableDeclaration *node, LLVMBackendState &llvmState) {
        llvm::Type *varType = resolveLlvmType(node->expressionType().value(), llvmState);

        const auto variableName = node->expressionToken().lexical();
        if (node->constant() && !varType->isStructTy()) {
            llvmState.addNamedValue(variableName, nullptr);
            // Handle constant variable declaration if needed
            if (const auto initialValue = node->initialValue()) {
                if (llvm::Value *initValue = codegen_base(initialValue.value(), llvmState)) {
                    llvmState.addNamedValue(variableName, initValue);
                } else {
                    assert(false && "Failed to generate initial value for constant");
                    return nullptr;
                }
            }
            return llvmState.findVariable(variableName);
        }


        llvm::AllocaInst *alloca = llvmState.Builder->CreateAlloca(varType, nullptr,
                                                                   variableName);
        llvmState.addNamedAllocation(variableName, alloca, node->expressionType().value());

        if (const auto initialValue = node->initialValue()) {
            if (const auto stringConstant = dynamic_cast<ast::RawStringConstant *>(initialValue.value())) {
                const auto strValue = codegen(stringConstant, llvmState);

                llvmState.Builder->CreateMemCpy(alloca,
                                                llvm::MaybeAlign(),
                                                strValue,
                                                llvm::MaybeAlign(),
                                                stringConstant->value().size() + 1);
                return alloca;
            } else if (varType->isStructTy()) {
                const auto strValue = codegen_base(initialValue.value(), llvmState);
                if (strValue) {
                    llvm::Value *value = nullptr;
                    value = (strValue->getType()->isPointerTy())
                                ? strValue
                                : getLoadStorePointerOperand(strValue);
                    const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                    const size_t size = DL.getTypeAllocSize(varType);

                    llvmState.Builder->CreateMemCpy(alloca,
                                                    llvm::MaybeAlign(),
                                                    value,
                                                    llvm::MaybeAlign(),
                                                    size);
                }

                return alloca;
            } else if (varType->isArrayTy()) {
                const auto arrayValue = codegen_base(initialValue.value(), llvmState);
                if (arrayValue && arrayValue->getType()->isArrayTy()) {
                    llvmState.Builder->CreateStore(arrayValue, alloca);
                    return alloca;
                }
                if (arrayValue) {
                    llvm::Value *value = (arrayValue->getType()->isPointerTy())
                                             ? arrayValue
                                             : getLoadStorePointerOperand(arrayValue);

                    const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                    const size_t size = DL.getTypeAllocSize(varType);

                    llvmState.Builder->CreateMemCpy(alloca,
                                                    llvm::MaybeAlign(),
                                                    value,
                                                    llvm::MaybeAlign(),
                                                    size);
                }
                return alloca;
            }
            if (llvm::Value *initValue = codegen_base(initialValue.value(), llvmState)) {
                llvmState.Builder->CreateStore(initValue, alloca);
            } else {
                assert(false && "Failed to generate initial value for variable");
                return nullptr;
            }
        } else {
            // Default initialization
            if (varType->isIntegerTy()) {
                llvm::Value *defaultValue = llvm::ConstantInt::get(varType, 0);
                llvmState.Builder->CreateStore(defaultValue, alloca);
            } else if (varType->isFloatingPointTy()) {
                llvm::Value *defaultValue = llvm::ConstantFP::get(varType, 0.0);
                llvmState.Builder->CreateStore(defaultValue, alloca);
            } else if (varType->isPointerTy()) {
                llvm::Value *defaultValue = llvm::ConstantPointerNull::get(
                    llvm::cast<llvm::PointerType>(varType));
                llvmState.Builder->CreateStore(defaultValue, alloca);
            } else if (varType->isStructTy()) {
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const size_t size = DL.getTypeAllocSize(varType);
                llvmState.Builder->CreateMemSetInline(alloca, llvm::MaybeAlign(),
                                                      llvm::ConstantInt::get(
                                                          llvm::Type::getInt8Ty(*llvmState.TheContext), 0),
                                                      llvm::ConstantInt::get(
                                                          llvm::Type::getInt32Ty(*llvmState.TheContext), size));
            } else if (varType->isArrayTy()) {
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const size_t size = DL.getTypeAllocSize(varType);
                llvmState.Builder->CreateMemSetInline(alloca, llvm::MaybeAlign(),
                                                      llvm::ConstantInt::get(
                                                          llvm::Type::getInt8Ty(*llvmState.TheContext), 0),
                                                      llvm::ConstantInt::get(
                                                          llvm::Type::getInt32Ty(*llvmState.TheContext), size));
            } else {
                assert(false && "Unsupported variable type for default initialization");
                return nullptr;
            }
        }

        return alloca; // Return the allocation instruction
    }

    llvm::Value *codegen(const ast::NumberConstant *node, LLVMBackendState &llvmState) {
        switch (node->numberType()) {
            case ast::NumberType::INTEGER:
                if (node->expressionType()) {
                    const auto llvmType = resolveLlvmType(node->expressionType().value(), llvmState, false, true);
                    const auto intType = std::dynamic_pointer_cast<types::IntegerType>(node->expressionType().value());
                    return llvm::ConstantInt::get(llvmType, std::get<int64_t>(node->value()), intType->isSigned());
                }
                return llvm::ConstantInt::get(*llvmState.TheContext,
                                              llvm::APInt(node->numBits(), std::get<int64_t>(node->value()), true));
            case ast::NumberType::HEX_NUMBER:
            case ast::NumberType::BIN_NUMBER:
            case ast::NumberType::OCT_NUMBER:
                return llvm::ConstantInt::get(*llvmState.TheContext,
                                              llvm::APInt(node->numBits(), std::get<uint64_t>(node->value()), false));
            case ast::NumberType::FLOAT:
                return llvm::ConstantFP::get(llvmState.Builder->getFloatTy(), std::get<float>(node->value()));
            case ast::NumberType::DOUBLE:
                return llvm::ConstantFP::get(llvmState.Builder->getDoubleTy(), std::get<double>(node->value()));
            case ast::NumberType::BOOLEAN:
                if (std::get<bool>(node->value())) {
                    return llvm::ConstantInt::getTrue(*llvmState.TheContext);
                }
                return llvm::ConstantInt::getFalse(*llvmState.TheContext);
            case ast::NumberType::NULLPTR:
                return llvm::ConstantPointerNull::get(llvmState.Builder->getPtrTy());
            case ast::NumberType::CHAR:
                return llvm::ConstantInt::get(*llvmState.TheContext,
                                              llvm::APInt(8, static_cast<uint64_t>(std::get<int64_t>(node->value())),
                                                          false));
        }
        assert(false && "unknown number type in codegen");
        return nullptr;
    }

    llvm::Value *codegen(const ast::RawStringConstant *node, const LLVMBackendState &llvmState) {
        return getOrCreateGlobalString(llvmState, node->value(), "");
    }

    llvm::Value *codegen(const ast::StringConstant *node, LLVMBackendState &llvmState) {
        const auto stringValue = node->value();
        const auto strValue = getOrCreateGlobalString(llvmState, stringValue, "");
        const auto sliceLLVMType = resolveLlvmType(node->expressionType().value(), llvmState);
        if (llvmState.Builder->GetInsertBlock() == nullptr) {
            auto initializer = llvm::ConstantStruct::get(
                llvm::cast<llvm::StructType>(sliceLLVMType),
                llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext), stringValue.size()),
                llvm::ConstantExpr::getBitCast(strValue, llvm::PointerType::getUnqual(*llvmState.TheContext)));
            return new llvm::GlobalVariable(
                *llvmState.TheModule,
                sliceLLVMType,
                false,
                llvm::GlobalValue::ExternalLinkage,
                initializer,
                "string_slice_global");
        }
        const auto alloca = llvmState.Builder->CreateAlloca(sliceLLVMType, nullptr,
                                                            "string_slice_alloca");
        const auto dataPtr = llvmState.Builder->CreateStructGEP(sliceLLVMType, alloca, 1, "data_ptr");
        const auto lengthPtr = llvmState.Builder->CreateStructGEP(sliceLLVMType, alloca, 0, "length_ptr");

        llvmState.Builder->CreateStore(strValue, dataPtr);
        llvmState.Builder->CreateStore(llvm::ConstantInt::get(
                                           llvm::Type::getInt64Ty(*llvmState.TheContext),
                                           stringValue.size()), lengthPtr);
        return alloca;
    }

    static llvm::FunctionType *generateFunctionTypeForSignature(
        const std::shared_ptr<ast::FunctionSignature> &functionType,
        LLVMBackendState &llvm_state) {
        std::vector<llvm::Type *> arg_types;
        for (const auto &arg: functionType->args()) {
            assert(arg.type.has_value() && "Argument type must be resolved before code generation");
            arg_types.push_back(resolveLlvmType(arg.type.value(), llvm_state));
        }
        return llvm::FunctionType::get(resolveLlvmType(functionType->expressionType().value(), llvm_state), arg_types,
                                       false);
    }

    llvm::Value *codegen(ast::MethodCallNode *node, LLVMBackendState &llvmState) {
        const auto methodName = node->functionName();
        const auto objectValue = codegen_base(node->instanceNode(), llvmState);
        if (!objectValue) {
            assert(false && "Failed to generate object value for method call");
            return nullptr;
        }
        if (methodName == "length") {
            assert(node->args().empty() && "length expects exactly zero argument");
            if (!objectValue) {
                assert(false && "Failed to generate argument for length function");
                return nullptr;
            }
            auto referenceType = node->instanceNode()->expressionType().value();
            if (const auto &pointerType = std::dynamic_pointer_cast<types::ReferenceType>(referenceType)) {
                referenceType = pointerType->baseType();
            }
            const auto arrayType = resolveLlvmType(referenceType, llvmState);

            if (arrayType->isArrayTy()) {
                const auto length = arrayType->getArrayNumElements();
                return llvm::ConstantInt::get(llvm::Type::getInt32Ty(*llvmState.TheContext), length);
            }
        }
        std::vector<llvm::Value *> args;
        const auto returnTypeKind = node->expressionType().value()->typeKind();
        const bool isStructReturn = (returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                     types::TypeKind::SLICE);
        llvm::Value *returnAlloca = nullptr;
        if (isStructReturn) {
            const auto llvmReturnType = resolveLlvmType(node->expressionType().value(), llvmState);
            returnAlloca = llvmState.AllocVariable(llvmReturnType, "struct_return_alloca");
            args.push_back(returnAlloca);
        }
        args.push_back(objectValue);
        for (const auto &arg: node->args()) {
            if (const auto value = codegen_base(arg.get(), llvmState)) {
                args.push_back(value);
            } else {
                return nullptr; // Error handling
            }
        }
        auto instanceType = node->instanceNode()->expressionType();
        if (const auto refTye = std::dynamic_pointer_cast<types::ReferenceType>(instanceType.value())) {
            instanceType = refTye->baseType();
        }
        const auto typeName = instanceType.has_value() ? instanceType.value()->rawTypeName() : "";
        const auto interfaceType = std::dynamic_pointer_cast<types::InterfaceType>(instanceType.value());
        if (interfaceType) {
            const auto methodOption = interfaceType->findMethodWithIndex(methodName);
            if (!methodOption) {
                std::cerr << "Method " << methodName << " not found in interface " << typeName << "\n";
                assert(false && "Method not declared before call");
                return nullptr; // Error handling
            }
            auto [method, methodIndex] = methodOption.value();

            // first member of the struct is the vtable pointer, second member is the data pointer
            //const auto vTableType = checkAndGenerateVTableForInterface(interfaceType, llvmState);
            auto ptrType = llvmState.Builder->getPtrTy();
            // const auto vtablePtr = llvmState.Builder->CreateConstInBoundsGEP1_32(ptrType, objectValue, 0,
            //     "vtable_ptr");
            const auto vtable = llvmState.Builder->CreateLoad(ptrType, objectValue, "vtable");
            const auto methodType = generateFunctionTypeForSignature(method, llvmState);

            const auto methodPtrPtr = llvmState.Builder->CreateConstInBoundsGEP1_32(
                ptrType, vtable, methodIndex, "method_ptr_ptr");

            const auto methodPtr = llvmState.Builder->CreateLoad(ptrType,
                                                                 methodPtrPtr, "method_ptr");

            const auto call = llvmState.Builder->CreateCall(methodType, methodPtr, args);
            auto resultType = resolveLlvmType(method->expressionType().value(),
                                              llvmState);
            if (method->expressionType().value()->typeKind() == types::TypeKind::STRUCT) {
                call->addRetAttr(llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                                       resultType));
                call->addRetAttr(llvm::Attribute::Writable);
                call->addRetAttr(llvm::Attribute::DeadOnUnwind);
                call->addRetAttr(llvm::Attribute::NoAlias);
            }
            if (method->expressionType().value()->typeKind() != types::TypeKind::VOID) {
                const auto result = llvmState.Builder->CreateAlloca(resultType);
                llvmState.Builder->CreateStore(call, result);
                return llvmState.Builder->CreateLoad(resultType, result);
            }

            return nullptr;
        }
        std::string mangleName(typeName);
        mangleName += "::" + methodName;
        auto functionCall = llvmState.TheModule->getFunction(mangleName);
        if (!functionCall) {
            mangleName = typeName + "::" + node->functionSignature();
            functionCall = llvmState.TheModule->getFunction(mangleName);
        }
        if (!functionCall) {
            for (auto &func: llvmState.TheModule->functions()) {
                std::cerr << "Available function: " << func.getName().str() << "\n";
            }
            std::cerr << "Method " << mangleName << " not found in structure.\n";
            assert(false && "Method not declared before call");

            return nullptr; // Error handling
        }
        const auto call = llvmState.Builder->CreateCall(functionCall, args);
        if (isStructReturn) {
            call->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                                        resolveLlvmType(
                                                                            node->expressionType().value(),
                                                                            llvmState)));
            call->addParamAttr(0, llvm::Attribute::Writable);
            call->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            call->addParamAttr(0, llvm::Attribute::NoAlias);
        }

        if (!functionCall->getReturnType()->isVoidTy()) {
            const auto result = llvmState.Builder->CreateAlloca(functionCall->getReturnType());
            llvmState.Builder->CreateStore(call, result);
            return llvmState.Builder->CreateLoad(functionCall->getReturnType(), result);
        }
        return returnAlloca;
    }


    llvm::Value *codegen(ast::FunctionCallNode *node, LLVMBackendState &llvmState) {
        if (node->functionName() == "sizeof") {
            assert(node->args().empty() && "sizeof expects exactly zero arguments");

            const auto llvmType = resolveLlvmType(node->genericType().value(), llvmState);
            const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
            const uint64_t typeSize = DL.getTypeAllocSize(llvmType);
            return llvm::ConstantInt::get(llvm::Type::getInt64Ty(*llvmState.TheContext), typeSize);
        }


        auto functionCall = llvmState.TheModule->getFunction(node->functionName());
        if (!functionCall) {
            if (auto functionDefinition = llvmState.findFunction(node->functionName())) {
                auto functionName = functionDefinition.value()->functionName();
                const auto external = functionDefinition.value()->getAnnotationsOfType<types::ExternalAnnotation>();
                for (auto &annotation: external) {
                    llvmState.addExternalLibrary(annotation->library());
                    if (annotation->externalName()) {
                        functionName = annotation->externalName().value();
                    }
                }
                functionCall = llvmState.TheModule->getFunction(functionName);
            }
        }
        if (!functionCall) {
            functionCall = llvmState.TheModule->getFunction(node->functionSignature());
        }
        if (!functionCall && node->functionDefinition()) {
            functionCall = llvmState.TheModule->getFunction(node->functionDefinition().value()->functionSignature());
        }

        const auto functionVar = llvmState.findVariable(node->functionName());
        // call the function through function pointer
        if (!functionCall && functionVar) {
            const auto type = llvmState.findVariableType(node->functionName());
            const auto functionType = resolveLlvmType(type, llvmState, false);

            std::vector<llvm::Value *> args;
            size_t i = 0;
            for (const auto &arg: node->args()) {
                if (auto value = codegen_base(arg.get(), llvmState)) {
                    args.push_back(value);
                } else {
                    return nullptr; // Error handling
                }
                i++;
            }
            const auto call = llvmState.Builder->CreateCall(llvm::cast<llvm::FunctionType>(functionType),
                                                            functionVar, args);
            if (!llvm::cast<llvm::FunctionType>(functionType)->getReturnType()->isVoidTy())
                return call;
            return nullptr;
        }
        if (auto unionType = std::dynamic_pointer_cast<types::UnionType>(node->expressionType().value())) {
            const auto variant = unionType->getVariant(node->functionName());
            if (variant && variant->type == types::UnionVariantType::TUPLE) {
                llvm::Type *varType = resolveLlvmType(unionType, llvmState);

                llvm::AllocaInst *alloca = llvmState.Builder->CreateAlloca(varType, nullptr,
                                                                           node->expressionToken().lexical());
                std::vector<llvm::Constant *> elements;
                auto variantIndex = unionType->getVariantIndex(node->functionName());

                size_t byteOffset = 0;
                byteOffset += 4;
                llvmState.Builder->CreateStore(llvmState.Builder->getInt32(variantIndex), alloca);
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

                for (size_t i = 0; i < variant.value().associatedTypes.size(); i++) {
                    const auto arg = node->args()[i];
                    const auto argType = resolveLlvmType(arg->expressionType().value(), llvmState);
                    const auto value = codegen_base(arg.get(), llvmState);

                    const auto offsetLhs = llvmState.Builder->CreateConstGEP1_32(
                        llvmState.Builder->getInt8Ty(), alloca, byteOffset, "tuple_offset");
                    byteOffset += DL.getTypeAllocSize(argType);

                    if (arg->expressionType().value()->typeKind() == types::TypeKind::STRUCT or
                        arg->expressionType().value()->typeKind() == types::TypeKind::SLICE) {
                        llvmState.Builder->CreateMemCpy(offsetLhs, llvm::MaybeAlign(),
                                                        value, llvm::MaybeAlign(),
                                                        DL.getTypeAllocSize(argType));
                    } else {
                        llvmState.Builder->CreateStore(value, offsetLhs);
                    }
                }
                return alloca;
            }
        }

        if (!functionCall) {
            for (auto &func: llvmState.TheModule->functions()) {
                std::cerr << "Available function: " << func.getName().str() << "\n";
            }
            std::cerr << "Function " << node->functionSignature() << " not found in module.\n";
            assert(false && "Function not declared before call");

            return nullptr; // Error handling
        }
        std::vector<llvm::Value *> args;

        const auto isStructReturn = functionCall->getParamStructRetType(0) != nullptr;


        llvm::Value *returnValuePtr = nullptr;
        if (isStructReturn) {
            returnValuePtr = llvmState.Builder->CreateAlloca(
                resolveLlvmType(node->expressionType().value(), llvmState), nullptr, "struct_return_alloca");
            args.push_back(returnValuePtr);
        }
        for (const auto &arg: node->args()) {
            if (auto value = codegen_base(arg.get(), llvmState)) {
                if (arg->expressionType().value()->typeKind() == types::TypeKind::POINTER) {
                    auto ptrType = std::dynamic_pointer_cast<types::TypeWithBaseType>(arg->expressionType().value());
                    if (ptrType->baseType()->typeKind() == types::TypeKind::STRUCT) {
                        auto structType = std::dynamic_pointer_cast<types::StructType>(ptrType->baseType());
                        assert(structType && "Argument type is not a struct");
                        assert(node->functionDefinition() && "Function definition must be available for struct type");
                        const auto funcDef = node->functionDefinition().value();
                        const auto param = funcDef->getParam(args.size() - (isStructReturn ? 1 : 0));
                        assert(param && "Parameter not found in function definition");

                        if (auto paramPtrType = std::dynamic_pointer_cast<
                            types::TypeWithBaseType>(param->type.value())) {
                            if (auto paramType = std::dynamic_pointer_cast<types::InterfaceType>(
                                paramPtrType->baseType())) {
                                // Handle struct parameter
                                const auto type = llvmState.Builder->getPtrTy();
                                const auto index = structType->getInterfaceIndex(paramType);
                                auto gep = llvmState.Builder->CreateConstGEP1_32(type, value, index, "arg_vtable");
                                args.push_back(gep);
                                continue;
                            }
                        }
                    }
                } else if (arg->expressionType().value()->typeKind() == types::TypeKind::UNION) {
                    auto llvmArgType = resolveLlvmType(arg->expressionType().value(), llvmState);
                    auto unionAlloc = llvmState.Builder->CreateAlloca(
                        llvmArgType, nullptr, "union_alloc");

                    if (value->getType()->isArrayTy())
                        llvmState.Builder->CreateStore(value, unionAlloc);
                    else
                        createMemCpy(llvmState, unionAlloc, value, llvmArgType);

                    args.push_back(unionAlloc);
                    continue;
                } else if (arg->expressionType().value()->typeKind() == types::TypeKind::ARRAY && node->
                           functionDefinition()) {
                    const auto funcDef = node->functionDefinition().value();
                    const auto param = funcDef->getParam(args.size() - (isStructReturn ? 1 : 0));
                    const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();

                    if (param->type.value()->typeKind() == types::TypeKind::SLICE) {
                        auto sliceType = resolveLlvmType(param->type.value(), llvmState);
                        auto alloc = llvmState.Builder->CreateAlloca(sliceType, nullptr, "slice_alloca");

                        auto llvmArgType = resolveLlvmType(arg->expressionType().value(), llvmState);

                        const auto indexPointer =
                                llvmState.Builder->CreateStructGEP(sliceType, alloc, 0, "slice_index");
                        const auto dataPointer =
                                llvmState.Builder->CreateStructGEP(sliceType, alloc, 1, "slice_data");
                        const auto alignment = DL.getPrefTypeAlign(indexPointer->getType());

                        llvmState.Builder->CreateAlignedStore(
                            llvmState.Builder->getInt64(llvmArgType->getArrayNumElements()), indexPointer, alignment);
                        llvmState.Builder->CreateAlignedStore(value, dataPointer, alignment);

                        args.push_back(alloc);
                        continue;
                    }
                }
                args.push_back(value);
            } else {
                assert(false && "Failed to generate argument for function call");
                return nullptr; // Error handling
            }
        }
        const auto call = llvmState.Builder->CreateCall(functionCall, args);
        if (node->functionName() == "malloc" || node->functionName() == "calloc")
            call->addRetAttr(llvm::Attribute::NoAlias);
        size_t argIndexOffset = 0;
        if (isStructReturn) {
            call->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                                        resolveLlvmType(
                                                                            node->expressionType().value(),
                                                                            llvmState)));
            call->addParamAttr(0, llvm::Attribute::Writable);
            call->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            call->addParamAttr(0, llvm::Attribute::NoAlias);
            argIndexOffset = 1;
        }
        for (size_t argNum = 0; argNum < args.size(); ++argNum) {
            if (isStructReturn && argNum == 0) {
                continue; // Skip the hidden struct return pointer argument
            }
            const size_t actualArgNum = argNum - argIndexOffset;
            const auto argType = node->args()[actualArgNum]->expressionType();

            // struct arguments that cannot be passed as value need to be passed by pointer with the byval attribute
            if (argType.has_value() && (argType.value()->typeKind() == types::TypeKind::STRUCT or argType.value()->
                                        typeKind() == types::TypeKind::SLICE)) {
                const auto llvmArgType = resolveLlvmType(argType.value(), llvmState);

                call->addParamAttr(static_cast<unsigned>(argNum), llvm::Attribute::NoUndef);
                call->addParamAttr(static_cast<unsigned>(argNum),
                                   llvm::Attribute::getWithByValType(*llvmState.TheContext, llvmArgType));
            }
        }


        if (!functionCall->getReturnType()->isVoidTy()) {
            const auto result = llvmState.Builder->CreateAlloca(functionCall->getReturnType());
            llvmState.Builder->CreateStore(call, result);
            return llvmState.Builder->CreateLoad(functionCall->getReturnType(), result);
        }
        return returnValuePtr;
    }

    void handleDeferStack(LLVMBackendState &llvmState) {
        for (auto &defer: llvmState.deferStack) {
            for (auto deferedExpression: defer.deferedStatements) {
                codegen_base(deferedExpression, llvmState);
            }
        }
        llvmState.deferStack.clear();
    }

    llvm::Value *codegen(const ast::ReturnStatement *node, LLVMBackendState &llvmState) {
        llvmState.currentBreakBlock.BlockUsed = true;
        for (auto alloc: llvmState.lifeTimeValues) {
            llvmState.Builder->CreateLifetimeEnd(alloc);
        }
        if (const auto returnValue = node->returnValue()) {
            llvm::Value *retValue = llvm_backend::codegen_base(returnValue.value(), llvmState);
            const auto parentFunction = llvmState.Builder->GetInsertBlock()->getParent();
            assert(parentFunction && "Return statement not inside a function");
            if (parentFunction->getReturnType()->isVoidTy()) {
                const auto returnArg = parentFunction->getArg(0);
                const auto llvmArgType = returnArg->getParamStructRetType();
                const auto memcpyCall = llvm::Intrinsic::getDeclaration(
                    llvmState.TheModule.get(), llvm::Intrinsic::memcpy,
                    {
                        llvmState.Builder->getPtrTy(), llvmState.Builder->getPtrTy(),
                        llvmState.Builder->getInt64Ty()
                    });
                std::vector<llvm::Value *> memcopyArgs;
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const uint64_t structSize = DL.getTypeAllocSize(llvmArgType);
                if (retValue->getType()->isStructTy()) {
                    retValue = llvm::getLoadStorePointerOperand(retValue);
                }
                memcopyArgs.push_back(llvmState.Builder->CreateBitCast(returnArg, llvmState.Builder->getPtrTy()));
                memcopyArgs.push_back(llvmState.Builder->CreateBitCast(retValue, llvmState.Builder->getPtrTy()));
                memcopyArgs.push_back(llvmState.Builder->getInt64(structSize));
                memcopyArgs.push_back(llvmState.Builder->getFalse());
                llvmState.Builder->CreateCall(memcpyCall, memcopyArgs);
                handleDeferStack(llvmState);
                return llvmState.Builder->CreateRetVoid();
            }
            if (retValue->getType()->isPointerTy() && (
                    parentFunction->getReturnType()->isStructTy() or parentFunction->getReturnType()->isArrayTy())) {
                const auto loadedValue = llvmState.Builder->CreateLoad(parentFunction->getReturnType(), retValue);
                handleDeferStack(llvmState);
                return llvmState.Builder->CreateRet(loadedValue);
            }
            handleDeferStack(llvmState);
            return llvmState.Builder->CreateRet(retValue);
        }
        handleDeferStack(llvmState);
        return llvmState.Builder->CreateRetVoid();
    }

    llvm::DIType *resolveMetaTypeForType(LLVMBackendState &llvmState,
                                         const std::shared_ptr<types::VariableType> &value) {
        auto &builder = llvmState.DBuilder;
        switch (value->typeKind()) {
            case types::TypeKind::INT: {
                auto type = std::dynamic_pointer_cast<types::IntegerType>(value);
                return builder->createBasicType(value->name(), type->size(), llvm::dwarf::DW_ATE_signed);
            }
            case types::TypeKind::FLOAT:
                return builder->createBasicType(value->name(), 32, llvm::dwarf::DW_ATE_float);
            case types::TypeKind::DOUBLE:
                return builder->createBasicType(value->name(), 64, llvm::dwarf::DW_ATE_float);
            case types::TypeKind::STRING:
                break;
            case types::TypeKind::BOOL:
                return builder->createBasicType(value->name(), 1, llvm::dwarf::DW_ATE_boolean);
            case types::TypeKind::VOID:
                return builder->createNullPtrType();
            case types::TypeKind::STRUCT:
            case types::TypeKind::SLICE: {
                auto structType = std::dynamic_pointer_cast<types::StructType>(value);
                //             DICompositeType *createStructType(
                // DIScope *Scope, StringRef Name, DIFile *File, unsigned LineNumber,
                // uint64_t SizeInBits, uint32_t AlignInBits, DINode::DIFlags Flags,
                // DIType *DerivedFrom, DINodeArray Elements, unsigned RunTimeLang = 0,
                // DIType *VTableHolder = nullptr, StringRef UniqueIdentifier = "");
                llvm::DIFile *Unit = llvmState.DBuilder->createFile(llvmState.KSDbgInfo.TheCU->getFilename(),
                                                                    llvmState.KSDbgInfo.TheCU->getDirectory());
                llvm::DIScope *FContext = Unit;
                int LineNumber = 0; // TODO
                size_t size = 0;
                size_t alignInBits = 0;
                llvm::DINode::DIFlags flags = llvm::DINode::DIFlags::FlagPublic;
                std::vector<llvm::Metadata *> elements;
                return builder->createStructType(FContext, structType->name(), Unit, LineNumber, size, alignInBits,
                                                 flags, nullptr, builder->getOrCreateArray(elements));
            }
            case types::TypeKind::POINTER: {
                auto ptrType = std::dynamic_pointer_cast<types::TypeWithBaseType>(value);
                return builder->createPointerType(resolveMetaTypeForType(llvmState, ptrType->baseType()), 64, 0,
                                                  std::nullopt, value->name());
            }
            case types::TypeKind::ARRAY:
                break;
            case types::TypeKind::ENUM:
                break;
            case types::TypeKind::GENERIC:
                break;
            case types::TypeKind::FUNCTION:
                break;
            case types::TypeKind::INTERFACE:
                break;
            case types::TypeKind::UNION:
                break;
        }
        // TODO rest is not implemented
        return builder->createNullPtrType();
    }

    static llvm::DISubroutineType *CreateFunctionType(LLVMBackendState &llvmState,
                                                      ast::FunctionDefinitionBase *function) {
        std::vector<llvm::Metadata *> EltTys;
        // TODO
        for (auto arg: function->args()) {
            EltTys.emplace_back(resolveMetaTypeForType(llvmState, arg.type.value()));
        }


        return llvmState.DBuilder->createSubroutineType(llvmState.DBuilder->getOrCreateTypeArray(EltTys));
    }

    llvm::Value *codegen(ast::LambdaExpression *node, LLVMBackendState &llvmState) {
        llvmState.newScope();
        const auto returnTypeKind = node->resolvedReturnType().value()->typeKind();
        const auto llvmReturnType = resolveLlvmType(node->resolvedReturnType().value(), llvmState, false, true);
        const bool isStructReturn = ((returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                      types::TypeKind::SLICE) and not canStructBeAValue(
                                         node->expressionType().value(), llvmState));
        const auto resultType = isStructReturn
                                    ? llvm::Type::getVoidTy(*llvmState.TheContext)
                                    : llvmReturnType;
        std::vector<llvm::Type *> params;
        if (isStructReturn) {
            params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
        }
        for (const auto &param: node->args()) {
            if ((param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                 types::TypeKind::SLICE) and !canStructBeAValue(
                    param.type.value(), llvmState)) {
                params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
            } else {
                params.push_back(resolveLlvmType(param.type.value(), llvmState));
            }
        }
        llvm::FunctionType *FT = llvm::FunctionType::get(resultType, params, false);
        constexpr auto linkage = llvm::Function::PrivateLinkage;

        const auto functionDefinition = llvm::Function::Create(FT, linkage, "",
                                                               llvmState.TheModule.get());

        auto oldBasicBlock = llvmState.Builder->GetInsertBlock();
        llvm::BasicBlock *functionBaseBlock = llvm::BasicBlock::Create(*llvmState.TheContext,
                                                                       functionDefinition->getName(),
                                                                       functionDefinition);

        llvmState.Builder->SetInsertPoint(functionBaseBlock);
        std::vector<std::string> argNames;


        if (isStructReturn) {
            functionDefinition->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                 resolveLlvmType(node->expressionType().value(),
                                                                 llvmState)));
            functionDefinition->addParamAttr(0, llvm::Attribute::Writable);
            functionDefinition->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            functionDefinition->addParamAttr(0, llvm::Attribute::NoAlias);
        }
        const size_t offset = (isStructReturn) ? 1 : 0;
        for (auto &arg: functionDefinition->args()) {
            if (isStructReturn && arg.getArgNo() == 0) {
                arg.setName("ret");
                continue;
            }
            auto &param = node->args()[arg.getArgNo() - offset];
            arg.setName(param.name.lexical());
            // Create an alloca for this variable.
            const auto varType = resolveLlvmType(param.type.value(), llvmState);
            llvm::AllocaInst *alloca;
            if (varType->isFunctionTy()) {
                alloca = llvmState.Builder->CreateAlloca(llvm::PointerType::getUnqual(*llvmState.TheContext), nullptr,
                                                         arg.getName() + ".addr");
            } else {
                alloca = llvmState.Builder->CreateAlloca(varType, nullptr, arg.getName() + ".addr");
            }
            // Store the initial value into the alloca.
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE) {
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const size_t size = DL.getTypeAllocSize(varType);
                llvmState.Builder->CreateMemCpy(alloca,
                                                llvm::MaybeAlign(),
                                                &arg,
                                                llvm::MaybeAlign(),
                                                size);
            } else if (varType->isFunctionTy()) {
                llvmState.Builder->CreateStore(
                    llvmState.Builder->CreatePointerCast(&arg, llvm::PointerType::getUnqual(*llvmState.TheContext)),
                    alloca);
            } else {
                llvmState.Builder->CreateStore(&arg, alloca);
            }
            // Add arguments to variable symbol table.
            llvmState.addNamedAllocation(std::string(arg.getName()), alloca, param.type.value());
            argNames.push_back(arg.getName().str());
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE) {
                arg.addAttr(llvm::Attribute::getWithByValType(*llvmState.TheContext,
                                                              resolveLlvmType(param.type.value(), llvmState)));
                arg.addAttr(llvm::Attribute::NoUndef);
            }
        }
        if (llvmState.DBuilder) {
            llvm::DIFile *Unit = llvmState.DBuilder->createFile(llvmState.KSDbgInfo.TheCU->getFilename(),
                                                                llvmState.KSDbgInfo.TheCU->getDirectory());
            llvm::DIScope *FContext = Unit;
            unsigned LineNo = 0;
            unsigned ScopeLine = 0;
            llvm::DISubprogram *SP = llvmState.DBuilder->createFunction(
                FContext, "", llvm::StringRef(), Unit, LineNo,
                CreateFunctionType(llvmState, node),
                ScopeLine,
                llvm::DINode::FlagPrototyped,
                llvm::DISubprogram::SPFlagDefinition);
            functionDefinition->setSubprogram(SP);
            llvmState.KSDbgInfo.LexicalBlocks.push_back(SP);
        }

        codegen_base(node->block(), llvmState);
        functionDefinition->addFnAttr(llvm::Attribute::MustProgress);
        functionDefinition->addFnAttr(llvm::Attribute::NoFree);

        for (auto &argName: argNames) {
            llvmState.removeNamedAllocation(argName);
        }


        llvm::AttrBuilder b(*llvmState.TheContext);
        b.addAttribute("frame-pointer", "all");
        functionDefinition->addFnAttrs(b);
        if (!node->expressionType() || node->expressionType().value()->typeKind() == types::TypeKind::VOID) {
            auto &defer = llvmState.findDeferForBlock(llvmState.Builder->GetInsertBlock());
            for (auto deferedExpression: defer.deferedStatements) {
                codegen_base(deferedExpression, llvmState);
            }
            llvmState.removeDeferForBlock(llvmState.Builder->GetInsertBlock());
            llvmState.Builder->CreateRetVoid();
        }

        if (llvm::verifyFunction(*functionDefinition, &llvm::errs())) {
            llvmState.TheFPM->run(*functionDefinition, *llvmState.TheFAM);
        }
        llvmState.clearNamedAllocations();
        llvmState.clearNamedValues();
        llvmState.swapScope();
        if (llvmState.DBuilder)
            llvmState.KSDbgInfo.LexicalBlocks.pop_back();

        llvmState.Builder->SetInsertPoint(oldBasicBlock);
        return functionDefinition;
    }

    void codegen(ast::ExternFunctionDefinition *node, LLVMBackendState &llvmState) {
        const auto returnTypeKind = node->expressionType().value()->typeKind();

        const auto llvmReturnType = resolveLlvmType(node->expressionType().value(), llvmState, false, true);

        const bool isStructReturn = ((returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                      types::TypeKind::SLICE) and not canStructBeAValue(
                                         node->expressionType().value(), llvmState));


        const auto resultType = isStructReturn
                                    ? llvm::Type::getVoidTy(*llvmState.TheContext)
                                    : llvmReturnType;
        std::vector<llvm::Type *> params;
        if (isStructReturn) {
            params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
        }
        for (const auto &param: node->args()) {
            if ((param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                 types::TypeKind::SLICE) and !canStructBeAValue(
                    param.type.value(), llvmState)) {
                params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
            } else {
                params.push_back(resolveLlvmType(param.type.value(), llvmState));
            }
        }
        llvm::FunctionType *FT = llvm::FunctionType::get(resultType, params, false);
        constexpr auto linkage = llvm::Function::ExternalLinkage;
        // handle annotations
        auto externalAnnotations = node->getAnnotationsOfType<types::ExternalAnnotation>();
        std::string functionName = node->functionName();
        for (auto &annotation: externalAnnotations) {
            llvmState.addExternalLibrary(annotation->library());
            if (annotation->externalName()) {
                functionName = annotation->externalName().value();
            }
        }


        const auto functionDefinition = llvm::Function::Create(FT, linkage, functionName,
                                                               llvmState.TheModule.get());

        functionDefinition->setCallingConv(llvm::CallingConv::C);
        std::vector<std::string> argNames;
        const size_t offset = (isStructReturn) ? 1 : 0;

        for (auto &arg: functionDefinition->args()) {
            if (isStructReturn && arg.getArgNo() == 0) {
                arg.setName("ret");
                continue;
            }
            auto &param = node->args()[arg.getArgNo() - offset];
            arg.setName(param.name.lexical());
        }
        //attributes #1 = { nocallback nofree nosync nounwind speculatable willreturn memory(none) }

        if (functionDefinition->getName() == "malloc" || functionDefinition->getName() == "calloc") {
            functionDefinition->addRetAttr(llvm::Attribute::NoAlias);
            functionDefinition->addFnAttr(llvm::Attribute::NoFree);
            functionDefinition->addFnAttr(llvm::Attribute::NoUnwind);
            functionDefinition->addFnAttr(llvm::Attribute::WillReturn);
            functionDefinition->addFnAttr(llvm::Attribute::Speculatable);
            functionDefinition->addFnAttr(llvm::Attribute::Memory);
            functionDefinition->addFnAttr(llvm::Attribute::NoSync);
            functionDefinition->addFnAttr(llvm::Attribute::NoCallback);
        }
        if (isStructReturn) {
            functionDefinition->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                 resolveLlvmType(node->expressionType().value(),
                                                                 llvmState)));
            functionDefinition->addParamAttr(0, llvm::Attribute::Writable);
            functionDefinition->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            functionDefinition->addParamAttr(0, llvm::Attribute::NoAlias);
        }

        if (llvm::verifyFunction(*functionDefinition, &llvm::errs())) {
            llvmState.TheFPM->run(*functionDefinition, *llvmState.TheFAM);
        }
    }

    void codegen_functionstub(ast::FunctionDefinition *node, LLVMBackendState &llvmState) {
        const auto returnTypeKind = node->expressionType().value()->typeKind();
        const bool isStructReturn = (returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                     types::TypeKind::SLICE);
        const auto resultType = isStructReturn
                                    ? llvm::Type::getVoidTy(*llvmState.TheContext)
                                    : resolveLlvmType(node->expressionType().value(), llvmState);
        std::vector<llvm::Type *> params;
        if (isStructReturn) {
            params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
        }
        for (const auto &param: node->args()) {
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE or param.type.value()->typeKind() ==
                types::TypeKind::UNION) {
                params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
            } else {
                params.push_back(resolveLlvmType(param.type.value(), llvmState));
            }
        }
        llvm::FunctionType *FT = llvm::FunctionType::get(resultType, params, false);
        auto linkage = llvm::Function::ExternalLinkage;
        std::string mangledName = node->functionName();
        if (node->functionName() != "main") {
            linkage = llvm::Function::PrivateLinkage;
            mangledName = node->functionSignature();
        }
        if (node->parentStruct()) {
            mangledName = node->parentStruct().value()->rawTypeName() + "::" + mangledName;
        }
        // uncomment for debugging
        //std::cerr << "Creating function stub for " << mangledName << "\n";

        const auto functionDefinition = llvm::Function::Create(FT, linkage, mangledName,
                                                               llvmState.TheModule.get());
        functionDefinition->addFnAttr(llvm::Attribute::MustProgress);
        functionDefinition->addFnAttr(llvm::Attribute::NoFree);
        functionDefinition->setDSOLocal(true);

        llvm::AttrBuilder b(*llvmState.TheContext);
        b.addAttribute("frame-pointer", "all");
        functionDefinition->addFnAttrs(b);
        if (isStructReturn) {
            functionDefinition->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                 resolveLlvmType(node->expressionType().value(),
                                                                 llvmState)));
            functionDefinition->addParamAttr(0, llvm::Attribute::Writable);
            functionDefinition->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            functionDefinition->addParamAttr(0, llvm::Attribute::NoAlias);
        }
    }


    void codegen(ast::FunctionDefinition *node, LLVMBackendState &llvmState) {
        llvmState.newScope();
        llvmState.deferStack.clear();
        std::vector<llvm::Type *> params;
        if (llvmState.DBuilder) {
            const auto &sourceLocation = node->expressionToken().source_location;
            if (!llvmState.KSDbgInfo.compileUnits.contains(sourceLocation.filename)) {
                const auto file = std::filesystem::path(sourceLocation.filename);
                llvmState.KSDbgInfo.TheCU = llvmState.DBuilder->createCompileUnit(
                    llvm::dwarf::DW_LANG_C,
                    llvmState.DBuilder->createFile(file.filename().string(), file.parent_path().string()),
                    "Zeus Compiler", false, "", 0);
                llvmState.KSDbgInfo.compileUnits[sourceLocation.filename] = llvmState.KSDbgInfo.TheCU;
            } else {
                llvmState.KSDbgInfo.TheCU = llvmState.KSDbgInfo.compileUnits[sourceLocation.filename];
            }
        }


        for (const auto &param: node->args()) {
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE || param.type.value()->typeKind() == types::TypeKind::UNION) {
                params.push_back(llvm::PointerType::getUnqual(*llvmState.TheContext));
            } else {
                params.push_back(resolveLlvmType(param.type.value(), llvmState));
            }
        }
        auto mangledName = node->functionSignature();
        if (node->functionName() == "main") {
            mangledName = "main";
        }
        if (node->parentStruct()) {
            mangledName = node->parentStruct().value()->rawTypeName() + "::" + mangledName;
        }
        const auto functionDefinition = llvmState.TheModule->getFunction(mangledName);
        assert(functionDefinition && "Function definition not found in module");

        llvm::BasicBlock *functionBaseBlock = llvm::BasicBlock::Create(*llvmState.TheContext,
                                                                       functionDefinition->getName(),
                                                                       functionDefinition);

        llvmState.Builder->SetInsertPoint(functionBaseBlock);
        std::vector<std::string> argNames;


        const auto returnTypeKind = node->expressionType().value()->typeKind();
        const bool isStructReturn = (returnTypeKind == types::TypeKind::STRUCT or returnTypeKind ==
                                     types::TypeKind::SLICE);

        if (isStructReturn) {
            functionDefinition->addParamAttr(0, llvm::Attribute::getWithStructRetType(*llvmState.TheContext,
                                                 resolveLlvmType(node->expressionType().value(),
                                                                 llvmState)));
            functionDefinition->addParamAttr(0, llvm::Attribute::Writable);
            functionDefinition->addParamAttr(0, llvm::Attribute::DeadOnUnwind);
            functionDefinition->addParamAttr(0, llvm::Attribute::NoAlias);
        }
        const size_t offset = (isStructReturn) ? 1 : 0;
        for (auto &arg: functionDefinition->args()) {
            if (isStructReturn && arg.getArgNo() == 0) {
                arg.setName("ret");
                continue;
            }
            auto &param = node->args()[arg.getArgNo() - offset];
            arg.setName(param.name.lexical());
            // Create an alloca for this variable.
            const auto varType = resolveLlvmType(param.type.value(), llvmState);
            llvm::AllocaInst *alloca;
            if (varType->isFunctionTy()) {
                alloca = llvmState.Builder->CreateAlloca(llvm::PointerType::getUnqual(*llvmState.TheContext), nullptr,
                                                         arg.getName() + ".addr");
            } else {
                alloca = llvmState.Builder->CreateAlloca(varType, nullptr, arg.getName() + ".addr");
            }
            llvmState.Builder->CreateLifetimeStart(alloca);
            llvmState.lifeTimeValues.push_back(alloca);
            // Store the initial value into the alloca.
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE or param.type.value()->typeKind() ==
                types::TypeKind::UNION) {
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const size_t size = DL.getTypeAllocSize(varType);
                llvmState.Builder->CreateMemCpy(alloca,
                                                llvm::MaybeAlign(),
                                                &arg,
                                                llvm::MaybeAlign(),
                                                size);
            } else if (varType->isFunctionTy()) {
                llvmState.Builder->CreateStore(
                    llvmState.Builder->CreatePointerCast(&arg, llvm::PointerType::getUnqual(*llvmState.TheContext)),
                    alloca);
            } else {
                llvmState.Builder->CreateStore(&arg, alloca);
            }
            // Add arguments to variable symbol table.
            llvmState.addNamedAllocation(std::string(arg.getName()), alloca, param.type.value());
            argNames.push_back(arg.getName().str());
            if (param.type.value()->typeKind() == types::TypeKind::STRUCT or param.type.value()->typeKind() ==
                types::TypeKind::SLICE) {
                arg.addAttr(llvm::Attribute::getWithByValType(*llvmState.TheContext,
                                                              resolveLlvmType(param.type.value(), llvmState)));
                arg.addAttr(llvm::Attribute::NoUndef);
            }
        }
        if (llvmState.DBuilder) {
            llvm::DIFile *Unit = llvmState.DBuilder->createFile(llvmState.KSDbgInfo.TheCU->getFilename(),
                                                                llvmState.KSDbgInfo.TheCU->getDirectory());
            llvm::DIScope *FContext = Unit;
            unsigned LineNo = node->expressionToken().source_location.row;
            unsigned ScopeLine = (*node->block()->statements().begin())->expressionToken().source_location.row;
            llvm::DISubprogram *SP = llvmState.DBuilder->createFunction(
                FContext, mangledName, functionDefinition->getName(), Unit, LineNo,
                CreateFunctionType(llvmState, node),
                ScopeLine,
                llvm::DINode::FlagPrototyped,
                llvm::DISubprogram::SPFlagDefinition);
            functionDefinition->setSubprogram(SP);
            llvmState.KSDbgInfo.LexicalBlocks.push_back(SP);
        }

        codegen_base(node->block(), llvmState);
        functionDefinition->addFnAttr(llvm::Attribute::MustProgress);
        functionDefinition->addFnAttr(llvm::Attribute::NoFree);

        for (auto &argName: argNames) {
            llvmState.removeNamedAllocation(argName);
        }


        llvm::AttrBuilder b(*llvmState.TheContext);
        b.addAttribute("frame-pointer", "all");
        functionDefinition->addFnAttrs(b);
        if (!node->expressionType() || node->expressionType().value()->typeKind() == types::TypeKind::VOID) {
            auto &defer = llvmState.findDeferForBlock(llvmState.Builder->GetInsertBlock());
            for (auto deferedExpression: defer.deferedStatements) {
                codegen_base(deferedExpression, llvmState);
            }
            llvmState.removeDeferForBlock(llvmState.Builder->GetInsertBlock());
            for (auto alloc: llvmState.lifeTimeValues) {
                llvmState.Builder->CreateLifetimeEnd(alloc);
            }
            llvmState.Builder->CreateRetVoid();
        }
        llvmState.lifeTimeValues.clear();

        if (llvm::verifyFunction(*functionDefinition, &llvm::errs())) {
            llvmState.TheFPM->run(*functionDefinition, *llvmState.TheFAM);
        }
        llvmState.clearNamedAllocations();
        llvmState.clearNamedValues();
        llvmState.swapScope();
        if (llvmState.DBuilder) {
            llvmState.KSDbgInfo.LexicalBlocks.pop_back();
        }
    }

    void init_context(LLVMBackendState &context, const std::string &moduleName,
                      const compiler::CompilerOptions &options) {
        context.TheContext = std::make_unique<llvm::LLVMContext>();
        context.TheModule = std::make_unique<llvm::Module>(moduleName, *context.TheContext);
        context.Builder = std::make_unique<llvm::IRBuilder<> >(*context.TheContext);
        context.TheFPM = std::make_unique<llvm::FunctionPassManager>();
        context.TheMPM = std::make_unique<llvm::ModulePassManager>();
        context.TheFAM = std::make_unique<llvm::FunctionAnalysisManager>();
        context.TheMAM = std::make_unique<llvm::ModuleAnalysisManager>();

        context.ThePIC = std::make_unique<llvm::PassInstrumentationCallbacks>();
        context.TheSI = std::make_unique<llvm::StandardInstrumentations>(*context.TheContext,
                                                                         /*DebugLogging*/ true);

        context.TheSI->registerCallbacks(*context.ThePIC, context.TheMAM.get());
        if (options.ggdb) {
            context.DBuilder = std::make_unique<llvm::DIBuilder>(*context.TheModule);
        } else {
            context.DBuilder = nullptr;
        }

        // Add transform passes.
        if (options.buildMode == compiler::BuildMode::Release) {
            // Combine redundant instructions.
            context.TheFPM->addPass(llvm::InstCombinePass());
            // Reassociate expressions.
            context.TheFPM->addPass(llvm::ReassociatePass());
            // Eliminate Common SubExpressions.
            context.TheFPM->addPass(llvm::GVNPass());
            // Simplify the control flow graph (deleting unreachable blocks, etc).
            //context.TheFPM->addPass(llvm::SimplifyCFGPass());

            context.TheFPM->addPass(llvm::SCCPPass());

            context.TheFPM->addPass(llvm::LoopSimplifyPass());
            context.TheFPM->addPass(llvm::LoopUnrollPass());

            context.TheFPM->addPass(llvm::MemCpyOptPass());

            context.TheFPM->addPass(llvm::DCEPass());
            context.TheFPM->addPass(llvm::SinkingPass());
            context.TheMPM->addPass(llvm::AlwaysInlinerPass());


            context.TheMPM->addPass(llvm::PartialInlinerPass());
            context.TheMPM->addPass(llvm::ModuleInlinerPass());
            context.TheMPM->addPass(llvm::GlobalDCEPass());
            context.TheMPM->addPass(llvm::createModuleToFunctionPassAdaptor(
                llvm::DCEPass())); // Remove dead functions and global variables.
        }
        // Register analysis passes used in these transform passes.
        llvm::PassBuilder PB;
        const auto TheLAM = std::make_unique<llvm::LoopAnalysisManager>();
        const auto TheCGAM = std::make_unique<llvm::CGSCCAnalysisManager>();

        PB.registerModuleAnalyses(*context.TheMAM);
        PB.registerFunctionAnalyses(*context.TheFAM);
        PB.crossRegisterProxies(*TheLAM, *context.TheFAM, *TheCGAM, *context.TheMAM);
    }

    // Register analysis passes used in these transform passes.
    llvm::PassBuilder PB;
    const auto TheLAM = std::make_unique<llvm::LoopAnalysisManager>();
    const auto TheCGAM = std::make_unique<llvm::CGSCCAnalysisManager>();
    const auto TheFAM = std::make_unique<llvm::FunctionAnalysisManager>();
    const auto TheMAM = std::make_unique<llvm::ModuleAnalysisManager>();

    llvm::Value *codegen_globalnode(ast::VariableDeclaration *node, LLVMBackendState &llvmState) {
        llvm::Type *varType = resolveLlvmType(node->expressionType().value(), llvmState);


        llvm::Constant *initializer = nullptr;


        if (const auto initialValue = node->initialValue()) {
            if (varType->isIntegerTy() || varType->isFloatingPointTy() || varType->isPointerTy()) {
                if (llvm::Value *initValue = codegen_base(initialValue.value(), llvmState)) {
                    if (auto constInit = llvm::dyn_cast<llvm::Constant>(initValue)) {
                        initializer = constInit;
                    } else {
                        assert(false && "Initial value for global variable must be a constant");
                        return nullptr;
                    }
                } else {
                    assert(false && "Failed to generate initial value for global variable");
                    return nullptr;
                }
            } else if (varType->isStructTy()) {
                if (llvm::Value *initValue = codegen_base(initialValue.value(), llvmState)) {
                    if (auto constInit = llvm::dyn_cast<llvm::Constant>(initValue)) {
                        initializer = constInit;
                    } else {
                        assert(false && "Initial value for global struct variable must be a constant");
                        return nullptr;
                    }
                } else {
                    assert(false && "Failed to generate initial value for global struct variable");
                    return nullptr;
                }
            }
        } else {
            // Default initialization
            if (varType->isIntegerTy()) {
                initializer = llvm::ConstantInt::get(varType, 0);
            } else if (varType->isFloatingPointTy()) {
                initializer = llvm::ConstantFP::get(varType, 0.0);
            } else if (varType->isPointerTy()) {
                initializer = llvm::ConstantPointerNull::get(
                    llvm::cast<llvm::PointerType>(varType));
            } else if (varType->isStructTy()) {
                const llvm::DataLayout &DL = llvmState.TheModule->getDataLayout();
                const size_t size = DL.getTypeAllocSize(varType);
            } else {
                assert(false && "Unsupported variable type for default initialization");
                return nullptr;
            }
        }
        auto *globalVar = new llvm::GlobalVariable(
            *llvmState.TheModule,
            initializer->getType(),
            node->constant(),
            llvm::GlobalValue::ExternalLinkage,
            initializer,
            node->expressionToken().lexical()
        );
        //llvmState.addNamedValue(node->expressionToken().lexical(), globalVar);
        return globalVar; // Return the allocation instruction
    }

    void codegen_global(ast::ASTNode *node, LLVMBackendState &context) {
        if (auto funcDef = dynamic_cast<ast::FunctionDefinition *>(node)) {
            llvm_backend::codegen_functionstub(funcDef, context);
        } else if (auto extFuncDef = dynamic_cast<ast::ExternFunctionDefinition *>(node)) {
            llvm_backend::codegen(extFuncDef, context);
        } else if (auto structDecl = dynamic_cast<ast::StructDeclaration *>(node)) {
            // ignore struct decls
        } else if (auto varDecl = dynamic_cast<ast::VariableDeclaration *>(node)) {
            codegen_globalnode(varDecl, context);
        }
    }


    void registerFunction(const std::shared_ptr<parser::Module> &module, LLVMBackendState &context) {
        for (auto &node: module->functions) {
            if (auto function = dynamic_cast<ast::FunctionDefinitionBase *>(node.get())) {
                context.registerFunction(function);
            }
        }
        for (auto &sub: module->modules) {
            registerFunction(sub, context);
        }
    }

    void codegen_module(const std::shared_ptr<parser::Module> &module, LLVMBackendState &context,
                        std::vector<std::string> &visitedModules) {
        visitedModules.push_back(module->modulePathName());
        for (auto &sub: module->modules) {
            if (visitedModules.end() != std::ranges::find(visitedModules,
                                                          sub->modulePathName())) {
                continue;
            }
            codegen_module(sub, context, visitedModules);
        }
        for (auto &node: module->nodes) {
            codegen_global(node.get(), context);
        }
        for (auto &node: module->functions) {
            codegen_global(node.get(), context);
        }
    }

    void codegen_functions(const std::shared_ptr<parser::Module> &module, LLVMBackendState &context) {
        for (auto &node: module->modules) {
            codegen_functions(node, context);
        }


        for (auto &node: module->functions) {
            if (auto funcDef = dynamic_cast<ast::FunctionDefinition *>(node.get())) {
                llvm_backend::codegen(funcDef, context);
            }
        }
    }
}

bool llvm_backend::generateExecutable(const compiler::CompilerOptions &options, const std::string &moduleName,
                                      std::ostream &errorStream,
                                      std::ostream &outputStream,
                                      const std::shared_ptr<parser::Module> &module,
                                      const std::vector<std::shared_ptr<types::VariableType> > &registeredTypes) {
    initializeLLVMBackend();
    LLVMBackendState context;
    init_context(context, moduleName, options);
    registerFunction(module, context);
    auto TargetTriple = llvm::sys::getDefaultTargetTriple();
    std::string Error;

    auto Target = llvm::TargetRegistry::lookupTarget(TargetTriple, Error);
    if (!Target) {
        llvm::errs() << Error << "\n" << "Tiplet: " << TargetTriple << "\n";
        return false;
    }
    auto CPU = "generic";
    auto Features = "";

    llvm::TargetOptions opt;
    auto TheTargetMachine = Target->createTargetMachine(TargetTriple, CPU, Features, opt, llvm::Reloc::PIC_);
    context.target = llvm::Triple(TargetTriple);
    context.TheModule->setDataLayout(TheTargetMachine->createDataLayout());

    createPrintfCall(*context.TheContext, *context.TheModule);
    std::vector<std::string> visitedModules;
    codegen_module(module, context, visitedModules);
    for (auto &type: registeredTypes) {
        if (auto typeWithMethods = std::dynamic_pointer_cast<types::VariableTypeWithMethods>(type)) {
            if (typeWithMethods->isGeneric()) {
                continue;
            }
            for (auto &method: typeWithMethods->methods()) {
                llvm_backend::codegen_functionstub(method.get(), context);
            }
        }
    }
    for (auto &type: registeredTypes) {
        if (auto typeWithMethods = std::dynamic_pointer_cast<types::VariableTypeWithMethods>(type)) {
            if (typeWithMethods->isGeneric()) {
                continue;
            }
            for (auto &method: typeWithMethods->methods()) {
                llvm_backend::codegen(method.get(), context);
            }
        }
    }
    codegen_functions(module, context);
    if (!llvm::verifyModule(*context.TheModule, &llvm::errs())) {
        if (options.buildMode == compiler::BuildMode::Release) {
            context.TheMPM->run(*context.TheModule, *context.TheMAM);
        }
    }

    auto basePath = options.outputDirectory;


    auto objectFileName = basePath / (moduleName + ".o");
    std::vector<std::string> objectFiles;
    objectFiles.emplace_back(objectFileName.string());
    std::error_code EC;
    llvm::raw_fd_ostream dest(objectFileName.string(), EC, llvm::sys::fs::OF_None);

    if (EC) {
        llvm::errs() << "Could not open file: " << EC.message();
        return false;
    }

    llvm::legacy::PassManager pass;
    if (options.buildMode == compiler::BuildMode::Release) {
        pass.add(llvm::createAlwaysInlinerLegacyPass());
        pass.add(llvm::createInstructionCombiningPass());
        TheTargetMachine->setOptLevel(llvm::CodeGenOptLevel::Default);
    } else {
        TheTargetMachine->setOptLevel(llvm::CodeGenOptLevel::None);
    }


    if (TheTargetMachine->addPassesToEmitFile(pass, dest, nullptr, llvm::CodeGenFileType::ObjectFile)) {
        llvm::errs() << "TheTargetMachine can't emit a file of this type";
        return false;
    }
    if (options.printLLVMIR) {
        context.TheModule->print(llvm::errs(), nullptr, false, false);
    }
    pass.run(*context.TheModule);
    dest.flush();
    if (context.DBuilder)
        context.DBuilder->finalize();
    dest.close();


    if (llvm::verifyModule(*context.TheModule, &llvm::errs()) and !context.DBuilder) {
        return false;
    }


    llvm::outs() << "Wrote " << objectFileName.string() << "\n";

    std::vector<std::string> flags;
    bool dynamicLinking = true;
    for (const auto &lib: context.linkerFlags) {
        flags.push_back("-l" + lib);
        if (lib != "c" && lib != "m" && lib != "pthread") {
            dynamicLinking = false;
        }
    }


    if (options.buildMode == compiler::BuildMode::Debug && context.target.getOS() != llvm::Triple::Win32) {
        flags.emplace_back("-fsanitize=address");
        flags.emplace_back("-fno-omit-frame-pointer");
    }

    std::string executableName = moduleName;

    if (context.target.getOS() == llvm::Triple::Win32) {
        executableName += ".exe";
        //flags.erase(std::ranges::find(flags, "-lc"));
    }
    for (const auto &libDir: options.libraryDirectories) {
        flags.push_back("-L" + libDir.string());
    }

    if (dynamicLinking) {
        if (options.fuseLd) {
            flags.push_back("-fuse-ld=" + *options.fuseLd);
        } else if (auto linker = detect_linker()) {
            flags.push_back("-fuse-ld=" + *linker);
        }
    }

    if (!link_modules(errorStream, basePath, executableName, flags, objectFiles)) {
        delete TheTargetMachine;
        return false;
    }

    if (options.runProgram) {
        if (!execute_command(outputStream, errorStream, (basePath / executableName).string(), options.runArguments)) {
            errorStream << "program could not be executed!\n";
            return false;
        }
    }
    delete TheTargetMachine;
    return true;
}
