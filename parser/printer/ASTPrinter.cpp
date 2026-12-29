#include "printer/ASTPrinter.h"

printer::PrintNode::PrintNode(ASTPrinter &printer, const size_t indentLevel) : indentLevel(indentLevel),
                                                                               printer(printer) {
}

printer::PrintNode &printer::PrintNode::operator=(PrintNode &&other) noexcept {
    PrintNode node(other.printer, other.indentLevel);
    return *this;
}

printer::PrintNode &printer::PrintNode::operator=(const PrintNode &other) noexcept {
    PrintNode node(other.printer, other.indentLevel);
    return *this;
}

printer::PrintNode printer::PrintNode::print(const std::string &nodeType, const std::string &name,
                                             const SourceLocation &location,
                                             const std::optional<std::shared_ptr<types::VariableType> > &variableType)
const {
    for (int i = 0; i < indentLevel; i++) {
        printer.ostream << " ";
    }
    printer.ostream << nodeType << " " << name;
    if (!location.filename.empty())
        printer.ostream << "<" << location.filename << ":" << location.row << ":" << location
                .col << ">";
    if (variableType) {
        printer.ostream << " '" << variableType.value()->name() << "'";
    }
    printer.ostream << "\n";
    return {printer, indentLevel + printer.settings.indent};
}

void printer::PrintNode::printComment(const std::optional<Token> &comment) const {
    if (!comment)
        return;
    std::ignore = print("DocComment", "...", comment.value().source_location);
}

printer::ASTPrinter::ASTPrinter(std::ostream &ostream, const PrintSettings &settings) : ostream(ostream),
    settings(settings) {
}
