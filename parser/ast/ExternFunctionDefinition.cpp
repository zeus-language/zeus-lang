//
// Created by stefan on 27.01.26.
//

#include "ast/ExternFunctionDefinition.h"

namespace ast {
    std::shared_ptr<ast::FunctionDefinitionBase> ExternFunctionDefinition::cloneFunction() {
        auto returnTypeClone = returnType().has_value()
                                   ? std::make_optional<std::shared_ptr<RawType> >(returnType().value()->clone())
                                   : std::nullopt;
        std::vector<std::shared_ptr<RawAnnotation> > annotationsClones;
        for (auto &annotation: rawAnnotations()) {
            annotationsClones.push_back(annotation->cloneAnnotation());
        }


        auto cloneNode = std::make_shared<ExternFunctionDefinition>(expressionToken(),
                                                                    lastDeclarationToken(),
                                                                    args(),
                                                                    std::move(returnTypeClone),
                                                                    std::move(annotationsClones),
                                                                    visibilityModifier());
        for (const auto &annotation: annotations()) {
            cloneNode->addAnnotation(annotation);
        }
        if (expressionType())
            cloneNode->setExpressionType(expressionType().value());
        return std::move(cloneNode);
    }

    bool ExternFunctionDefinition::isMethod() const {
        return false;
    }
}
