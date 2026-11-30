#pragma once
#include <algorithm>

#include "Environment.h"
#include "parser/Parser.h"

namespace types {
    struct TypeCheckResult {
        std::vector<parser::ParserMessasge> messages;
        std::vector<std::shared_ptr<VariableType> > registeredTypes;

        [[nodiscard]] bool hasError() const {
            return std::ranges::any_of(
                messages, [](const auto &msg) { return msg.outputType == parser::OutputType::ERROR; });
        }
    };

    struct TypeCheckOptions {
        bool checkUsage = true;
    };


    void type_check(const std::shared_ptr<parser::Module> &module, const env::Environment &environment,
                    const TypeCheckOptions &options,
                    TypeCheckResult &result);

    void evaluate_macros(std::shared_ptr<parser::Module> &module, const env::Environment &environment,
                         TypeCheckResult &result);
}
