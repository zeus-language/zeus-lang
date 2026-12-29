#pragma once
#include <optional>
#include <ostream>

#include "lexer/Lexer.h"
#include "types/VariableType.h"

namespace printer {
    struct PrintSettings {
        size_t indent = 4;
    };

    class ASTPrinter;

    class PrintNode {
        size_t indentLevel;
        ASTPrinter &printer;

    public:
        PrintNode(ASTPrinter &printer, size_t indentLevel);

        virtual ~PrintNode() = default;

        PrintNode(PrintNode &&) = default;

        PrintNode(const PrintNode &) = default;


        PrintNode &operator=(PrintNode &&) noexcept;

        PrintNode &operator=(const PrintNode &) noexcept;


        [[nodiscard]] PrintNode print(const std::string &nodeType, const std::string &name,
                                      const SourceLocation &location,
                                      const std::optional<std::shared_ptr<types::VariableType> > &variableType =
                                              std::nullopt) const;

        void printComment(const std::optional<Token> &comment) const;
    };


    class ASTPrinter {
        std::ostream &ostream;
        PrintSettings settings;

    public:
        explicit ASTPrinter(std::ostream &ostream, const PrintSettings &settings);

        virtual ~ASTPrinter() = default;

        friend PrintNode;
    };
}
