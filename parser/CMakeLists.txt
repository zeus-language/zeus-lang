project("parser")
set(CMAKE_CXX_STANDARD 23)


add_compile_definitions(ZEUS_PATH="${ZEUS_PATH}")

file(WRITE "${PROJECT_BINARY_DIR}/VERSION.TXT" "${ZEUS_VERSION_MAJOR}.${ZEUS_VERSION_MINOR}.${ZEUS_VERSION_PATCH}")

# configure a header file to pass some of the CMake settings
# to the source code
configure_file(
        "${PROJECT_SOURCE_DIR}/config.h.in"
        "${PROJECT_BINARY_DIR}/config.h"
)

add_library(${PROJECT_NAME} STATIC
        Lexer.cpp
        Parser.cpp
        TypeRegistry.cpp
        TypeChecker.cpp
        Environment.cpp
        ast/ASTNode.cpp
        ast/FunctionCallNode.cpp
        ast/ReturnStatement.cpp
        ast/StringConstant.cpp
        ast/RawStringConstant.cpp
        ast/NumberConstant.cpp
        ast/FunctionDefinition.cpp
        ast/ExternFunctionDefinition.cpp
        ast/VariableDeclaration.cpp
        ast/VariableAssignment.cpp
        ast/BlockNode.cpp
        ast/DerefNode.cpp
        ast/FunctionDefinitionBase.cpp
        ast/VariableAccess.cpp
        ast/FunctionSignature.cpp
        ast/InterfaceDeclaration.cpp
        ast/IfCondition.cpp
        ast/EnumAccess.cpp
        ast/AnnotatedNode.cpp
        ast/BinaryExpression.cpp
        ast/MatchExpression.cpp
        ast/DeferStatement.cpp
        ast/WhileLoop.cpp
        ast/ForLoop.cpp
        ast/RangeExpression.cpp
        ast/MethodCallNode.cpp
        ast/ReferenceAccess.cpp
        ast/TypeCast.cpp
        ast/Comparison.cpp
        ast/StructDeclaration.cpp
        ast/FieldAccess.cpp
        ast/ArrayAssignment.cpp
        ast/ArrayAccess.cpp
        ast/StructInitialization.cpp
        ast/FieldAssignment.cpp
        ast/BinaryAssignmentExpression.cpp
        ast/ArrayRepeatInitializer.cpp
        ast/ArrayInitializer.cpp
        ast/EnumDeclaration.cpp
        ast/LambdaExpression.cpp
        ast/UnionDeclaration.cpp
        ast/DestructureStruct.cpp

        include/parser/module.h
        module.cpp
        include/ast/RangeExpression.h
        include/ast/EnumDeclaration.h
        Scope.cpp
        include/types/Scope.h
        VariableType.cpp
        include/ast/RawAnnotation.h
        include/types/Annotation.h
        include/ast/AnnotatedNode.h

        TypeResolver.cpp

        printer/ASTPrinter.cpp

)
target_sources(${PROJECT_NAME} PRIVATE
)


target_include_directories(${PROJECT_NAME} PUBLIC include "${PROJECT_BINARY_DIR}")