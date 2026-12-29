//
// Created by stefan on 29.09.25.
//

#include "LanguageServer.h"

#include <config.h>
#include <lsp/connection.h>
#include <lsp/io/standard_io.h>
#include <lsp/message_handler.h>
#include <lsp/messages.h>

#include <future>
#include <iostream>
#include <string>

#include "ast/FieldAccess.h"
#include "ast/ForLoop.h"
#include "ast/FunctionCallNode.h"
#include "ast/FunctionDefinition.h"
#include "ast/LambdaExpression.h"
#include "ast/MatchExpression.h"
#include "ast/MethodCallNode.h"
#include "ast/ReferenceAccess.h"
#include "ast/StructDeclaration.h"
#include "ast/VariableAccess.h"
#include "lexer/Lexer.h"
#include "magic_enum/magic_enum.hpp"
#include "parser/module.h"
#include "parser/Parser.h"
#include "types/TypeChecker.h"

using namespace std::string_view_literals;

constexpr lsp::DiagnosticSeverity mapOutputTypeToSeverity(const parser::OutputType output) {
    switch (output) {
        case parser::OutputType::ERROR:
            return lsp::DiagnosticSeverity::Error;
        case parser::OutputType::HINT:
            return lsp::DiagnosticSeverity::Hint;
        case parser::OutputType::WARN:
            return lsp::DiagnosticSeverity::Warning;
    }
    return lsp::DiagnosticSeverity::Information;
}

constexpr bool tokenInRange(const Token &token, const size_t line, const size_t character) {
    return token.source_location.row == line + 1 && character + 1 >= token.source_location.col &&
           character + 1 <= token.source_location.col + token.source_location.num_bytes;
}

static lsp::Uri toUri(const std::string &filePath) {
    if (filePath.starts_with("file:")) {
        return lsp::Uri::parse(filePath);
    }
    return lsp::Uri::fileUriFromPath(filePath);
}

static std::vector<lsp::Diagnostic> buildDiagnosticsFromMessages(
    const std::unordered_map<std::string, std::vector<parser::ParserMessasge> > &messages,
    const std::string &targetUri) {
    std::vector<lsp::Diagnostic> diagnostics;

    const auto it = messages.find(targetUri);
    if (it == messages.end())
        return diagnostics;

    for (const auto &[outputType, token, message]: it->second) {
        lsp::Diagnostic diag;
        // adjust to 0-based indexing

        diag.range.start.line = static_cast<int>(token.source_location.row) - 1;
        diag.range.start.character = static_cast<int>(token.source_location.unicode_col()) - 1;
        diag.range.end.line = static_cast<int>(token.source_location.row) - 1;
        diag.range.end.character = static_cast<int>(
                                       token.source_location.unicode_col() + token.source_location.unicode_length()) -
                                   1;
        diag.severity = mapOutputTypeToSeverity(outputType);
        diag.message = message;
        diag.source = std::string("zeus");
        diag.relatedInformation = std::vector<lsp::DiagnosticRelatedInformation>{
            lsp::DiagnosticRelatedInformation{
                .location = lsp::Location{
                    .uri = toUri(token.source_location.filename),
                    .range = diag.range
                },
                .message = message
            }
        };
        diagnostics.push_back(std::move(diag));
    }

    return diagnostics;
}


static std::unordered_map<std::string, std::vector<parser::ParserMessasge> > collectDiagnostics(
    const std::set<std::filesystem::path> &rtlDirectories,
    const env::Environment &env,
    modules::ModuleCache &moduleCache,
    const lsp::Uri &uri,
    const std::string &text) {
    std::unordered_map<std::string, std::vector<parser::ParserMessasge> > errorsMap;
    const std::filesystem::path file_path(uri.path());
    const std::filesystem::path parentDir = file_path.parent_path();
    const auto tokens = lexer::lex_file(std::string(file_path.string()), text, false);

    auto result = parser::parse_tokens(tokens);
    const SourceLocation location = result.module->modulePath().empty()
                                        ? SourceLocation{}
                                        : result.module->modulePath()[0].source_location;
    result.module->setModulePath({Token(file_path.filename().string(), Token::IDENTIFIER, location)});
    std::set<std::filesystem::path> includeDirs;
    for (auto &dir: rtlDirectories) {
        if (std::filesystem::exists(dir)) {
            includeDirs.insert(dir);
        }
    }
    includeDirs.insert(parentDir);
    moduleCache.removeModule(file_path.string());

    modules::include_modules(includeDirs, moduleCache, env, true, result);

    types::TypeCheckResult type_check_result;
    auto options = types::TypeCheckOptions{
        .checkUsage = true
    };
    types::type_check(result.module, env, options, type_check_result);

    for (auto &mod: result.module->modules) {
        moduleCache.addModule(mod->sourceFilePath.string(), mod);
    }
    moduleCache.addModule(file_path.string(), result.module);
    if (result.messages.empty() && type_check_result.messages.empty()) {
        errorsMap[std::string(uri.path())] = {};
    } else {
        for (auto &error: result.messages) {
            errorsMap[error.token.source_location.filename].push_back(error);
        }
        for (const auto &msg: type_check_result.messages) {
            errorsMap[msg.token.source_location.filename].push_back(msg);
        }
    }

    return errorsMap;
}

/**
 *
 * @param type
 *                                 "namespace", "enum", "interface", "struct", "typeParameter",
                                "parameter", "variable", "property", "enumMember", "event", "function", "method",
                                "macro", "keyword", "modifier", "comment", "string", "number", "regexp", "operator"
 * @return
 */
std::optional<int> mapTokenType(const Token::Type type) {
    switch (type) {
        case Token::Type::MACRO_KEYWORD:
            return 12;
        case Token::Type::KEYWORD:
            return 13;
        case Token::Type::STRING:
        case Token::Type::RAW_STRING:
        case Token::Type::UNCLOSED_STRING:
        case Token::Type::UNCLOSED_RAW_STRING:
        case Token::Type::INTERPOLATED_STRING:
        case Token::Type::INTERPOLATION_START:
        case Token::Type::INTERPOLATION_END:
        case Token::Type::CHAR:
            return 16;
        case Token::Type::NUMBER:
        case Token::Type::NUMBER_WITH_SUFFIX:
        case Token::Type::HEX_NUMBER:
        case Token::Type::BIN_NUMBER:
        case Token::Type::OCT_NUMBER:
        case Token::Type::FLOAT_NUMBER:
            return 17;
        case Token::Type::LINE_COMMENT:
        case Token::Type::BLOCK_COMMENT:
            return 15;
        case Token::PLUS_EQUAL:
        case Token::INCREMENT:
        case Token::PLUS:
        case Token::MINUS:
        case Token::MINUS_EQUAL:
        case Token::MULTIPLY_EQUAL:
        case Token::AND:
        case Token::DECREMENT:
        case Token::DIV:
        case Token::DIV_EQUAL:
            return 19;
        case Token::Type::ANNOTATION:
            return 20;
        case Token::Type::IDENTIFIER:
        default:
            return std::nullopt;
    }
}


void processMultiLineToken(const Token &token, const int tokenType,
                           std::vector<uint32_t> &semanticTokens,
                           size_t &lastRow, size_t &lastCol) {
    const std::string &text = token.source_location.text();

    // Count newlines in token to determine if it's multi-line
    size_t newlineCount = 0;

    for (size_t i = 0; i < text.length(); ++i) {
        if (text[i] == '\n') {
            newlineCount++;
            break;
        }
    }

    if (newlineCount == 0) {
        // Single-line token - simple case
        if (lastRow != token.source_location.row - 1) {
            lastCol = 0;
        }
        // std::cerr << "type of token: " << tokenType << "\n";
        // std::cerr << "Emitting token at row " << token.source_location.row - 1 << ", col "
        //         << token.source_location.col - 1 << ", length " << token.source_location.num_bytes << "\n";

        semanticTokens.push_back(
            static_cast<uint32_t>(token.source_location.row - lastRow - 1)); // line delta
        semanticTokens.push_back(
            static_cast<uint32_t>(token.source_location.unicode_col() - lastCol - 1)); // startChar delta
        semanticTokens.push_back(static_cast<uint32_t>(token.source_location.unicode_length())); // length
        semanticTokens.push_back(tokenType); // tokenType
        semanticTokens.push_back(0); // tokenModifiers

        lastRow = token.source_location.row - 1;
        lastCol = token.source_location.unicode_col() - 1;
    } else {
        // Multi-line token
        size_t startCol = token.source_location.unicode_col() - 1;
        size_t currentRow = token.source_location.row - 1;

        size_t segmentStart = 0;
        for (size_t i = 0; i < text.length(); ++i) {
            if (i == text.length() - 1 || text[i] == '\n') {
                const size_t segmentLength = i - segmentStart;
                if (segmentLength > 0) {
                    // Emit token for this segment
                    if (lastRow != currentRow) {
                        lastCol = 0;
                    }

                    semanticTokens.push_back(
                        static_cast<uint32_t>(currentRow - lastRow)); // line delta
                    semanticTokens.push_back(
                        static_cast<uint32_t>(startCol - lastCol)); // startChar delta

                    semanticTokens.push_back(
                        static_cast<uint32_t>(count_unicode_characters(text, segmentStart, segmentLength))); // length
                    semanticTokens.push_back(tokenType); // tokenType
                    semanticTokens.push_back(0); // tokenModifiers

                    lastRow = currentRow;
                    lastCol = startCol + segmentLength;
                }

                // Move to next line
                currentRow++;
                startCol = 0;
                segmentStart = i + 1;
            }
        }
    }
}

LanguageServer::LanguageServer(lsp::LspOptions options, const env::Environment &env) : m_options(std::move(options)),
    m_env(env), m_moduleCache(true), m_endpoint(lsp::io::standardIO()) {
}

lsp::Opt<lsp::PositionEncodingKindEnum>
resolveEncoding(lsp::Opt<lsp::Array<lsp::PositionEncodingKindEnum> > encodings) {
    if (!encodings)
        return std::nullopt;
    for (const auto &encoding: encodings.value()) {
        if (encoding == lsp::PositionEncodingKind::UTF8)
            return lsp::PositionEncodingKind::UTF8;
    }
    return lsp::PositionEncodingKind::UTF16;
}

void LanguageServer::handleRequest() {
    try {
        auto connection = lsp::Connection(lsp::io::standardIO());
        //auto messageHandler = lsp::MessageHandler(std::move(connection));


        // Register callbacks
        m_endpoint.onInitialize([&](lsp::requests::Initialize::Params &&params) {
            lsp::InitializeResult result;
            if (params.capabilities.general) {
                auto encodings = params.capabilities.general.value().positionEncodings;
                result.capabilities.positionEncoding = resolveEncoding(encodings);
            }

            result.capabilities.textDocumentSync = lsp::TextDocumentSyncOptions{
                .openClose = true,
                .change = lsp::TextDocumentSyncKind::Full,
                .save = true
            };
            result.capabilities.hoverProvider = false;
            result.capabilities.definitionProvider = true;
            result.capabilities.declarationProvider = true;
            result.capabilities.diagnosticProvider = lsp::DiagnosticOptions{
                .interFileDependencies = true,
                .workspaceDiagnostics = false
            };
            result.capabilities.completionProvider = lsp::CompletionOptions{
                .triggerCharacters = std::vector<std::string>{".", ":"},
                .resolveProvider = true,

            };
            result.capabilities.semanticTokensProvider = lsp::SemanticTokensOptions{
                .legend = lsp::SemanticTokensLegend{
                    .tokenTypes = {
                        "namespace", "enum", "interface", "struct", "typeParameter",
                        "parameter", "variable", "property", "enumMember", "event", "function", "method",
                        "macro", "keyword", "modifier", "comment", "string", "number", "regexp", "operator",
                        "decorator"
                    },
                    .tokenModifiers = {
                        "declaration", "definition", "readonly", "static", "deprecated", "abstract",
                        "async", "modification", "documentation", "defaultLibrary"
                    }
                },
                .range = false,
                .full = true
            };
            result.capabilities.inlayHintProvider = lsp::InlayHintOptions{
                .resolveProvider = true
            };
            auto version = std::to_string(ZEUS_VERSION_MAJOR) + "." + std::to_string(ZEUS_VERSION_MINOR) + "." +
                           std::to_string(ZEUS_VERSION_PATCH);
            result.serverInfo = lsp::ServerInfo{.name = "zeusls", .version = version};

            return lsp::requests::Initialize::Result{
                .capabilities = result.capabilities, .serverInfo = result.serverInfo
            };
        });

        m_endpoint.onTextDocumentDidOpen(
                    [&](lsp::notifications::TextDocumentDidOpen::Params &&params) {
                        // store document
                        auto uri = params.textDocument.uri;
                        const auto uriString = params.textDocument.uri.toString();
                        auto text = params.textDocument.text;
                        m_openDocuments[uriString] = LspDocument{.uri = uriString, .text = text};

                        // compute diagnostics asynchronously using a detached thread and send PublishDiagnostics
                        std::ignore = std::async(std::launch::deferred,
                                                 [ uri = std::move(uri), text = std::move(text), this, rtl =
                                                     this->m_options.stdlibDirectories, &cache = m_moduleCache,
                                                     &env = this->m_env
                                                 ]() {
                                                     const auto messages =
                                                             collectDiagnostics(rtl, env, cache, uri, text);

                                                     for (const auto &file: messages | std::views::keys) {
                                                         const auto diagnostics = buildDiagnosticsFromMessages(
                                                             messages, file);
                                                         lsp::notifications::TextDocumentPublishDiagnostics::Params
                                                                 params2
                                                                 {
                                                                     .uri = toUri(file), .diagnostics = diagnostics
                                                                 };
                                                         m_endpoint.textDocumentPublishDiagnostics(
                                                             params2);
                                                     }
                                                 });
                    })
                .onTextDocumentDidChange(
                    [&](lsp::notifications::TextDocumentDidChange::Params &&params) {
                        const auto &uri = params.textDocument.uri;
                        // content changes: for Full sync the first change contains whole text
                        std::string text;
                        if (!params.contentChanges.empty()) {
                            text = std::get<lsp::TextDocumentContentChangeWholeDocument>(
                                params.contentChanges.front()).text;
                        }
                        m_openDocuments[uri.toString()] = LspDocument{.uri = uri.toString(), .text = text};
                        auto *cache = &m_moduleCache;
                        // async diagnostics
                        std::ignore = std::async(std::launch::deferred,
                                                 [ uri = uri, text = std::move(text), this, rtl = this->
                                                     m_options.stdlibDirectories, cache,
                                                     &env = this->m_env]() {
                                                     const auto messages =
                                                             collectDiagnostics(rtl, env, *cache, uri, text);
                                                     for (const auto &file: messages | std::views::keys) {
                                                         const auto diagnostics = buildDiagnosticsFromMessages(
                                                             messages, file);
                                                         lsp::notifications::TextDocumentPublishDiagnostics::Params
                                                                 params2
                                                                 {
                                                                     .uri = toUri(file), .diagnostics = diagnostics
                                                                 };
                                                         m_endpoint.textDocumentPublishDiagnostics(
                                                             params2);
                                                     }
                                                 }
                        );
                    })
                .onTextDocumentDidClose(
                    [&](lsp::notifications::TextDocumentDidClose::Params &&params) {
                        m_openDocuments.erase(params.textDocument.uri.toString());
                        m_moduleCache.removeModule(params.textDocument.uri.toString());
                    })
                .onTextDocumentDefinition(
                    [&](lsp::requests::TextDocumentDefinition::Params &&params) {
                        try {
                            return findDefinition(params);
                        } catch (const std::exception &e) {
                            std::cerr << "EXCEPTION: " << e.what() << std::endl;
                            return lsp::requests::TextDocumentDefinition::Result{};
                        }
                    })
                .onTextDocumentDiagnostic(
                    [&](lsp::requests::TextDocumentDiagnostic::Params &&params) {
                        auto diagnosticsReport = lsp::requests::TextDocumentDiagnostic::Result();
                        const auto &uri = params.textDocument.uri;
                        // content changes: for Full sync the first change contains whole text
                        const std::string text = m_openDocuments.at(uri.toString()).text;

                        try {
                            const auto messages = collectDiagnostics(this->m_options.stdlibDirectories, this->m_env,
                                                                     m_moduleCache, uri, text);
                            const auto diagnostics = buildDiagnosticsFromMessages(
                                messages, std::string(uri.path()));
                            auto fullDiagnosticsReport = lsp::RelatedFullDocumentDiagnosticReport{};
                            fullDiagnosticsReport.items = diagnostics;
                            std::cerr << "Found " << diagnostics.size() << " diagnostics\n";
                            diagnosticsReport = fullDiagnosticsReport;
                        } catch (const std::exception &e) {
                            std::cerr << "EXCEPTION: " << e.what() << std::endl;
                        }
                        return diagnosticsReport;
                    }).onWorkspaceDiagnostic(
                    [&](lsp::requests::WorkspaceDiagnostic::Params &&params) {
                        auto diagnosticsReport = lsp::requests::WorkspaceDiagnostic::Result();
                        std::map<lsp::Uri, lsp::WorkspaceFullDocumentDiagnosticReport> relatedDocuments;
                        for (const auto &[uri, value]: params.previousResultIds) {
                            std::cerr << "Workspace diagnostics requested for uri: " << uri.toString() << "\n";
                            // content changes: for Full sync the first change contains whole text
                            std::string text;
                            text = m_openDocuments.at(uri.toString()).text;
                            const auto messages = collectDiagnostics(this->m_options.stdlibDirectories, this->m_env,
                                                                     m_moduleCache, uri, text);
                            const auto diagnostics = buildDiagnosticsFromMessages(
                                messages, std::string(uri.path()));
                            auto report = lsp::WorkspaceFullDocumentDiagnosticReport{
                                .uri = uri
                            };
                            report.items = diagnostics;
                            diagnosticsReport.items.emplace_back(report);
                        }

                        return diagnosticsReport;
                    })
                .onTextDocumentCompletion(
                    [&](lsp::requests::TextDocumentCompletion::Params &&item) {
                        return findCompletions(item);
                    }).onTextDocumentSemanticTokensFull(
                    [&](lsp::requests::TextDocumentSemanticTokensFull::Params &&params) {
                        return semanticTokensFull(std::move(params));
                    })
                .onTextDocumentInlayHint(
                    [&](lsp::requests::TextDocumentInlayHint::Params &&params) {
                        return resolveInlayHints(std::move(params));
                    })
                .onCompletionItemResolve(
                    [&](lsp::requests::CompletionItemResolve::Params &&params) {
                        return resolveCompletionItem(params);
                    });
        m_endpoint.runMessageLoop();
    } catch (const lsp::MessageError &e) {
        std::cerr << "LSP Exception: " << e.what() << "\n";
        std::cerr << "LSP Exception code: " << e.code() << "\n";
        if (e.data())
            std::cerr << "LSP Exception data: " << e.data().value().string() << "\n";
    } catch (const std::exception &e) {
        std::cerr << "LSP ERROR: " << e.what() << std::endl;
    }
}

lsp::requests::TextDocumentSemanticTokensFull::Result LanguageServer::semanticTokensFull(const
    lsp::requests::TextDocumentSemanticTokensFull::Params &&params) {
    auto result = lsp::requests::TextDocumentSemanticTokensFull::Result();
    auto startTime = std::chrono::high_resolution_clock::now();
    const auto uri = params.textDocument.uri.toString();
    const auto [documentUri, text] = m_openDocuments.at(uri);
    const auto tokens = lexer::lex_file(uri, text, false);
    std::cerr << "Lexing took " << std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::high_resolution_clock::now() - startTime).count() << "ms\n";
    auto semanticTokens = lsp::SemanticTokens{
        .data = std::vector<uint32_t>{}
    };
    size_t lastRow = 0;
    size_t lastCol = 0;

    for (const auto &token: tokens) {
        if (auto tokenType = mapTokenType(token.type)) {
            // Use helper function to properly handle multi-line tokens
            // (especially block comments that span multiple lines)
            processMultiLineToken(token, tokenType.value(), semanticTokens.data,
                                  lastRow, lastCol);
        }
    }
    result.emplace(semanticTokens);
    std::cerr << "Semantic tokenization took " << std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::high_resolution_clock::now() - startTime).count() << "ms\n";
    return result;
}

void resolveInlayHintsForFunction(const ast::FunctionDefinition *funcDef, std::vector<lsp::InlayHint> &hints);

void resolveInlayHintsForLambda(const ast::LambdaExpression *funcDef, std::vector<lsp::InlayHint> &hints);

static void resolveInlayHintForNode(const ast::ASTNode *node, std::vector<lsp::InlayHint> &hints) {
    switch (node->nodeType()) {
        case ast::NodeType::FUNCTION_DEFINITION: {
            if (const auto funcDef = dynamic_cast<const ast::FunctionDefinition *>(node))
                resolveInlayHintsForFunction(funcDef, hints);
            else if (const auto lambda = dynamic_cast<const ast::LambdaExpression *>(node)) {
                resolveInlayHintsForLambda(lambda, hints);
            }
            break;
        }
        case ast::NodeType::VARIABLE_DECLARATION: {
            const auto varDecl = dynamic_cast<const ast::VariableDeclaration *>(node);
            if (!varDecl->type().has_value()) {
                lsp::InlayHint hint;
                hint.position.line = static_cast<uint32_t>(varDecl->expressionToken().source_location.row - 1);
                hint.position.character = static_cast<uint32_t>(varDecl->expressionToken().source_location.col
                                                                + varDecl->expressionToken().source_location.num_bytes -
                                                                1
                );
                if (varDecl->expressionType()) {
                    hint.label = ":" + varDecl->expressionType().value()->name();
                } else {
                    hint.label = ":unknown";
                }
                hint.kind = lsp::InlayHintKind::Type;
                hints.push_back(std::move(hint));
            }
            if (varDecl->initialValue().has_value()) {
                resolveInlayHintForNode(varDecl->initialValue().value(), hints);
            }
            break;
        }
        case ast::NodeType::MATCH_EXPRESSION: {
            const auto matchStmt = const_cast<ast::MatchExpression *>(dynamic_cast<const ast::MatchExpression *>(node));
            for (const auto &[matchKeys, expression]: matchStmt->matchCases()) {
                resolveInlayHintForNode(expression.get(), hints);
            }
            break;
        }
        case ast::NodeType::FOR_LOOP: {
            const auto forLoop = const_cast<ast::ForLoop *>(dynamic_cast<const ast::ForLoop *>(node));
            resolveInlayHintForNode(forLoop->block(), hints);
            break;
        }

        case ast::NodeType::BLOCK: {
            const auto blockStmt = const_cast<ast::BlockNode *>(dynamic_cast<const ast::BlockNode *>(node));
            for (const auto &stmt: blockStmt->statements()) {
                resolveInlayHintForNode(stmt.get(), hints);
            }
            break;
        }
        case ast::NodeType::STRUCT_DECLARATION: {
            auto structDecl = const_cast<ast::StructDeclaration *>(dynamic_cast<const ast::StructDeclaration *>(node));
            for (auto &fun: structDecl->methods()) {
                resolveInlayHintsForFunction(fun.get(), hints);
            }
        }
        default:
            break;
    }
}

void resolveInlayHintsForLambda(const ast::LambdaExpression *funcDef, std::vector<lsp::InlayHint> &hints) {
    for (const auto &node: funcDef->block()->statements()) {
        resolveInlayHintForNode(node.get(), hints);
    }
    SourceLocation last_location = funcDef->expressionToken().source_location;
    for (auto &arg: funcDef->args()) {
        if (!arg.rawType) {
            lsp::InlayHint hint;
            hint.position.line = static_cast<uint32_t>(arg.name.source_location.row - 1);
            hint.position.character = static_cast<uint32_t>(arg.name.source_location.col
                                                            + arg.name.source_location.num_bytes - 1);
            if (arg.type) {
                hint.label = ":" + arg.type.value()->name();
            } else {
                hint.label = ":unknown";
            }
            hint.kind = lsp::InlayHintKind::Type;
            hints.push_back(std::move(hint));
        }
        last_location = arg.name.source_location;
    }
    if (!funcDef->returnType()) {
        lsp::InlayHint hint;
        hint.position.line = static_cast<uint32_t>(last_location.row - 1);
        hint.position.character = static_cast<uint32_t>(last_location.col
                                                        + last_location.num_bytes);
        if (funcDef->resolvedReturnType()) {
            hint.label = ":" + funcDef->resolvedReturnType().value()->name();
        } else {
            hint.label = ":unknown";
            std::cerr << "Lambda expression has no return type\n";
        }
        hint.kind = lsp::InlayHintKind::Type;
        hints.push_back(std::move(hint));
    }
}

void resolveInlayHintsForFunction(const ast::FunctionDefinition *funcDef, std::vector<lsp::InlayHint> &hints) {
    if (!funcDef->returnType()) {
        SourceLocation last_location = funcDef->lastDeclarationToken().source_location;

        lsp::InlayHint hint;
        hint.position.line = static_cast<uint32_t>(last_location.row - 1);
        hint.position.character = static_cast<uint32_t>(last_location.col
                                                        + last_location.num_bytes);
        if (funcDef->resolvedReturnType()) {
            hint.label = ":" + funcDef->resolvedReturnType().value()->name();
        } else {
            hint.label = ":unknown";
        }
        hint.kind = lsp::InlayHintKind::Type;
        hints.push_back(std::move(hint));
    }
    for (const auto &node: funcDef->block()->statements()) {
        resolveInlayHintForNode(node.get(), hints);
    }
}

lsp::TextDocumentInlayHintResult LanguageServer::resolveInlayHints(
    const lsp::requests::TextDocumentInlayHint::Params &&params) {
    auto result = lsp::TextDocumentInlayHintResult();
    auto hints = lsp::Array<lsp::InlayHint>();
    const auto uri = params.textDocument.uri.toString();

    const auto path = std::string(params.textDocument.uri.path());

    const auto module = m_moduleCache.getModule(path);
    if (!module) {
        std::cerr << "Could not find module for path: " << path << "\n";
        for (auto name: m_moduleCache.modulePaths()) {
            std::cerr << "Module in cache: " << name << "\n";
        }
        return result;
    }

    for (const auto &node: module->nodes) {
        resolveInlayHintForNode(node.get(), hints);
    }
    for (const auto &node: module->functions) {
        resolveInlayHintForNode(node.get(), hints);
    }
    result = hints;
    return result;
}

lsp::requests::CompletionItemResolve::Result LanguageServer::resolveCompletionItem(
    const lsp::requests::CompletionItemResolve::Params &move) {
    auto result = lsp::requests::CompletionItemResolve::Result{};
    return move;
}


static void addToCompletionListIfMatches(lsp::CompletionItem item,
                                         lsp::CompletionList &completionList) {
    const auto containsItem = std::ranges::find(completionList.items, item.label,
                                                &lsp::CompletionItem::label);
    if (containsItem == completionList.items.end()) {
        completionList.items.push_back(std::move(item));
    }
}

static void addCompletionItemForModule(const parser::Module *module, const char *token,
                                       lsp::CompletionList &completions) {
    auto moduleName = module->modulePath().back().lexical();
    if (module->aliasName.has_value()) {
        moduleName = module->aliasName.value();
    }
    if (moduleName.find(token) != std::string::npos) {
        lsp::CompletionItem item;
        item.label = moduleName;
        item.insertText = moduleName + "::";
        item.insertTextMode = lsp::InsertTextMode::AdjustIndentation;
        item.kind = lsp::CompletionItemKind::Module;
        item.detail = "Module " + moduleName;
        addToCompletionListIfMatches(std::move(item), completions);
    }
}

static lsp::Opt<std::variant<std::string, lsp::MarkupContent> > resolveDocumentation(
    const std::optional<std::string> &blockCommentMarkdown) {
    if (!blockCommentMarkdown) {
        return std::nullopt;
    }
    lsp::MarkupContent result;
    result.kind = lsp::MarkupKind::Markdown;
    result.value = blockCommentMarkdown.value();
    return result;
}

static void addCompletionItemForFunction(const ast::FunctionDefinitionBase *function, const std::string &nsPrefix,
                                         const std::string &token,
                                         lsp::CompletionList &completions) {
    const auto &definedName = function->functionName();
    if (definedName.find(token) != std::string::npos) {
        lsp::CompletionItem item;
        item.label = function->functionName();
        auto insertText = function->functionName() + "(";
        for (size_t i = 0; i < function->args().size(); ++i) {
            insertText += "${" + std::to_string(i + 1) + ":" + function->args()[i].name.lexical() + "}";
            if (i < function->args().size() - 1) {
                insertText += ", ";
            }
        }
        insertText += ')';
        item.insertText = insertText;
        item.insertTextMode = lsp::InsertTextMode::AdjustIndentation;
        item.insertTextFormat = lsp::InsertTextFormat::Snippet;
        if (auto funcDef = dynamic_cast<const ast::FunctionDefinition *>(function)) {
            if (funcDef->isMethod()) {
                item.kind = lsp::CompletionItemKind::Method;
            } else {
                item.kind = lsp::CompletionItemKind::Function;
            }
        } else {
            item.kind = lsp::CompletionItemKind::Function;
        }

        item.detail = nsPrefix + function->functionSignature(false, true);
        item.documentation = resolveDocumentation(function->blockCommentMarkdown());
        addToCompletionListIfMatches(std::move(item), completions);
    }
}


static bool findMemberCompletion(lsp::requests::TextDocumentCompletion::Result &result,
                                 lsp::CompletionList completionList,
                                 std::optional<Token> foundToken, const parser::ParseResult &parseResult) {
    if (auto resultPair = parseResult.module->getNodeByToken(foundToken.value())) {
        auto [parent, node] = resultPair.value();
        if (auto varAccess = dynamic_cast<const ast::VariableAccess *>(node)) {
            auto varName = varAccess->expressionToken();
            if (varAccess->expressionType()) {
                auto varType = varAccess->expressionType().value();
                if (auto structType = std::dynamic_pointer_cast<types::StructType>(varType)) {
                    for (const auto &field: structType->fields()) {
                        lsp::CompletionItem item;
                        item.label = field.name;
                        item.kind = lsp::CompletionItemKind::Field;
                        item.detail = "Field of struct " + structType->name();
                        completionList.items.push_back(std::move(item));
                    }
                    for (auto &method: structType->methods()) {
                        lsp::CompletionItem item;
                        item.label = method->functionName();
                        item.insertText = method->functionName() + "()";
                        item.insertTextMode = lsp::InsertTextMode::AdjustIndentation;
                        item.kind = lsp::CompletionItemKind::Method;
                        item.detail = structType->name() + "." + method->functionSignature(false, true);
                        item.documentation = resolveDocumentation(method->blockCommentMarkdown());
                        completionList.items.push_back(std::move(item));
                    }
                }
                result = completionList;
                return true;
            }
            if (auto functionDef = dynamic_cast<ast::FunctionDefinition *>(parent)) {
                for (const auto &statement: functionDef->block()->statements()) {
                    if (auto varDefinition = dynamic_cast<ast::VariableDeclaration *>(statement.get())) {
                        auto definedName = varDefinition->expressionToken().lexical();
                        auto containsName = definedName.find(varName.lexical());
                        if (containsName != std::string::npos) {
                            lsp::CompletionItem item;
                            item.label = definedName;
                            item.kind = (varDefinition->constant())
                                            ? lsp::CompletionItemKind::Constant
                                            : lsp::CompletionItemKind::Variable;
                            if (varDefinition->expressionType()) {
                                item.detail = varDefinition->expressionType().value()->name();
                            } else {
                                item.detail = "Unknown type";
                            }
                            completionList.items.push_back(std::move(item));
                        }
                    }
                }
            } else {
                std::cerr << "Variable " << varName.lexical() << " has no type information\n";
            }
        } else if (auto fieldAccess = dynamic_cast<const ast::FieldAccess *>(node)) {
            if (fieldAccess->expressionType()) {
                if (auto structType = std::dynamic_pointer_cast<types::StructType>(
                    fieldAccess->expressionType().value())) {
                    for (const auto &[visibility,type, name]: structType->fields()) {
                        lsp::CompletionItem item;
                        item.label = name;
                        item.kind = lsp::CompletionItemKind::Field;
                        item.detail = "Field of struct " + structType->name();
                        completionList.items.push_back(std::move(item));
                    }
                    for (auto &method: structType->methods()) {
                        lsp::CompletionItem item;
                        item.label = method->functionName();
                        item.insertText = method->functionName() + "()";
                        item.insertTextMode = lsp::InsertTextMode::AdjustIndentation;
                        item.kind = lsp::CompletionItemKind::Method;
                        item.detail = structType->name() + "." + method->functionSignature(false, true);
                        completionList.items.push_back(std::move(item));
                    }
                    result = completionList;
                    return true;
                }
            } else {
                std::cerr << "Field access has no struct type information\n";
            }
        }
    } else {
        std::cerr << "No node found for token " << foundToken.value().lexical() << "\n";
    }
    return false;
}

static std::vector<Token> build_path_from_token_reverse(std::vector<Token> tokens, std::optional<Token> &foundToken,
                                                        bool &isUseCompletion) {
    std::vector<Token> pathTokens;
    while (true) {
        pathTokens.push_back(foundToken.value());
        auto previousTokenIt = std::find(tokens.rbegin(), tokens.rend(), foundToken.value());
        if (previousTokenIt != tokens.rend()) {
            std::optional<Token> previousToken = std::nullopt;
            for (auto it = previousTokenIt + 1; it != tokens.rend(); ++it) {
                if (it->type != Token::LINE_COMMENT &&
                    it->type != Token::BLOCK_COMMENT &&
                    it->type != Token::NS_SEPARATOR) {
                    previousToken = *it;
                    break;
                }
            }

            if (previousToken.has_value()) {
                if (previousToken->type != Token::Type::IDENTIFIER && previousToken->type !=
                    Token::Type::NS_SEPARATOR) {
                    if (previousToken->type == Token::Type::KEYWORD &&
                        previousToken->lexical() == "use") {
                        isUseCompletion = true;
                        std::cerr << "Found use statement for completion\n";
                    }
                    break;
                }
                foundToken = previousToken;
            } else {
                break;
            }
        } else {
            break;
        }
    }
    std::ranges::reverse(pathTokens);
    return pathTokens;
}

lsp::requests::TextDocumentCompletion::Result LanguageServer::findCompletionsForMembers(
    lsp::requests::TextDocumentCompletion::Result &result, lsp::CompletionList completionList,
    std::vector<Token> tokens, std::optional<Token> &foundToken, parser::ParseResult parseResult) const {
    auto previousTokenIt = std::find(tokens.rbegin(), tokens.rend(), foundToken.value());
    if (previousTokenIt != tokens.rend()) {
        std::optional<Token> previousToken = std::nullopt;
        for (auto it = previousTokenIt + 1; it != tokens.rend(); ++it) {
            if (it->type != Token::LINE_COMMENT &&
                it->type != Token::BLOCK_COMMENT) {
                previousToken = *it;
                break;
            }
        }
        if (previousToken.has_value()) {
            std::cerr << "Found previous token for namespace separator: " << previousToken->lexical()
                    << "\n";
            foundToken = previousToken;
        } else {
            std::cerr << "No previous token found for namespace separator\n";

            return result;
        }
    } else {
        std::cerr << "No previous token found for namespace separator\n";
        return result;
    }
    bool isUseCompletion = false;

    std::vector<Token> pathTokens = build_path_from_token_reverse(tokens, foundToken, isUseCompletion);
    std::cerr << "is use completion: " << isUseCompletion << "\n";

    auto completionResult = parseResult.module->findModulesByPathStart(
        pathTokens);
    for (const auto &mod: completionResult) {
        addCompletionItemForModule(mod.get(), "", completionList);
        if (!isUseCompletion) {
            for (const auto &function: mod->functions) {
                addCompletionItemForFunction(function.get(), mod->modulePathName(), "", completionList);
            }
        }
    }
    if (isUseCompletion) {
        completionResult = m_moduleCache.findModulesByPathStart(pathTokens);
        for (const auto &mod: completionResult) {
            addCompletionItemForModule(mod.get(), "", completionList);
        }
    }
    result = completionList;
    return result;
}

lsp::requests::TextDocumentCompletion::Result LanguageServer::findCompletions(
    const lsp::requests::TextDocumentCompletion::Params &params) {
    auto result = lsp::requests::TextDocumentCompletion::Result();

    const auto uri = params.textDocument.uri.toString();
    const auto &[_, text] = m_openDocuments.at(uri);

    auto completionList = lsp::CompletionList{
        .isIncomplete = true,
        .items = std::vector<lsp::CompletionItem>{}
    };
    result = completionList;
    auto size = (params.context.value().triggerCharacter) ? params.context.value().triggerCharacter.value().size() : 0;
    auto tokens = lexer::lex_file(uri, text, false);
    std::optional<Token> foundToken = std::nullopt;
    for (auto &token: tokens) {
        if (tokenInRange(token, params.position.line, params.position.character - size)) {
            foundToken = token;
            break;
        }
    }
    if (!foundToken.has_value()) {
        std::cerr << "No token found at position for completion\n";
        return result;
    }
    auto parseResult = parser::parse_tokens(tokens);

    modules::include_modules(this->m_options.stdlibDirectories, m_moduleCache, this->m_env, true, parseResult);
    types::TypeCheckResult typeCheckResult;
    constexpr auto options = types::TypeCheckOptions{
        .checkUsage = true
    };
    types::type_check(parseResult.module, this->m_env, options, typeCheckResult);
    for (auto &mod: parseResult.module->modules) {
        m_moduleCache.addModule(mod->sourceFilePath.string(), mod);
    }
    if (foundToken->type == Token::NS_SEPARATOR) {
        // handle member completions

        result = findCompletionsForMembers(result, completionList, tokens, foundToken, parseResult);
        return result;
    }

    if (findMemberCompletion(result, completionList, foundToken, parseResult)) return result;
    for (auto &function: parseResult.module->functions) {
        addCompletionItemForFunction(function.get(), "", foundToken.value().lexical(), completionList);
    }
    for (auto &importModule: parseResult.module->modules) {
        for (auto &function: importModule->functions) {
            addCompletionItemForFunction(function.get(), importModule->modulePathName(), foundToken.value().lexical(),
                                         completionList);
        }
    }
    for (const auto &keyword: lexer::keywords()) {
        if (auto containsName = keyword.find(foundToken.value().lexical()); containsName != std::string::npos) {
            lsp::CompletionItem item;
            item.label = keyword;
            item.kind = lsp::CompletionItemKind::Keyword;
            completionList.items.push_back(std::move(item));
        }
    }
    if (auto nodeResult = parseResult.module->getNodeByToken(foundToken.value())) {
        auto [parent,node] = nodeResult.value();
        if (auto parentFunction = dynamic_cast<ast::FunctionDefinition *>(parent)) {
            for (const auto &stmt: parentFunction->block()->statements()) {
                switch (stmt->nodeType()) {
                    case ast::NodeType::VARIABLE_DECLARATION: {
                        auto varDecl = dynamic_cast<ast::VariableDeclaration *>(stmt.get());
                        auto definedName = varDecl->expressionToken().lexical();
                        auto containsName = definedName.find(foundToken.value().lexical());
                        if (containsName != std::string::npos) {
                            lsp::CompletionItem item;
                            item.label = definedName;
                            item.kind = (varDecl->constant())
                                            ? lsp::CompletionItemKind::Constant
                                            : lsp::CompletionItemKind::Variable;
                            if (varDecl->expressionType()) {
                                item.detail = varDecl->expressionType().value()->name();
                            } else {
                                item.detail = "Unknown type";
                            }
                            completionList.items.push_back(std::move(item));
                        }
                        break;
                    }
                    default:
                        break;
                }
            }
        }
    }


    std::cerr << "Found token: " << foundToken.value().lexical() << "\n";
    std::cerr << "Providing " << completionList.items.size() << " completion items\n";
    result = completionList;
    return result;
}


lsp::requests::TextDocumentDefinition::Result LanguageServer::findDefinition(
    const lsp::requests::TextDocumentDefinition::Params &params) {
    auto result = lsp::requests::TextDocumentDefinition::Result();
    auto uri = params.textDocument.uri.toString();
    const auto [documentUri, text] = m_openDocuments.at(uri);
    auto tokens = lexer::lex_file(uri, text, false);
    std::optional<Token> foundToken = std::nullopt;
    for (auto &token: tokens) {
        if (tokenInRange(token, params.position.line, params.position.character)) {
            foundToken = token;
            break;
        }
    }
    if (!foundToken.has_value()) {
        std::cerr << "No token found at position\n";
        return result;
    }
    std::cerr << "found token: '" << foundToken->lexical() << "'\n";
    auto parseResult = parser::parse_tokens(tokens);
    std::cerr << "parsed tokens\n";
    modules::include_modules(this->m_options.stdlibDirectories, m_moduleCache, this->m_env, true, parseResult);
    types::TypeCheckResult typeCheckResult;
    constexpr auto options = types::TypeCheckOptions{
        .checkUsage = true
    };
    types::type_check(parseResult.module, this->m_env, options, typeCheckResult);
    std::cerr << "type checking finished\n";
    for (auto &mod: parseResult.module->modules) {
        m_moduleCache.addModule(mod->sourceFilePath.string(), mod);
    }
    for (auto &msg: typeCheckResult.messages) {
        msg.msg(std::cerr, true);
    }
    std::cerr << "updated cache\n";
    auto resultPair = parseResult.module->getNodeByToken(foundToken.value());
    std::cerr << "getNodeByToken finished\n";
    if (resultPair) {
        std::cerr << "Found node for token " << foundToken->lexical() << "\n";

        auto [parent, node] = resultPair.value();
        std::cerr << "nodetype: " << magic_enum::enum_name(node->nodeType()) << "\n";
        if (auto funcCall = dynamic_cast<const ast::FunctionCallNode *>(node)) {
            auto funcName = funcCall->functionName();
            std::cerr << "Found function " << funcName << "\n";
            auto funcResult = parseResult.module->findFunctionsByName(funcCall->modulePathName(), funcName);
            if (!funcResult)
                return result;
            if (const auto &[module, func] = funcResult.value(); func) {
                if (func->functionName() == funcName) {
                    std::cerr << "Found function definition for " << funcName << "\n" << func->expressionToken().
                            source_location.filename << "\n";
                    lsp::Location location;
                    location.uri = toUri(func->expressionToken().source_location.filename);
                    location.range.start.line = static_cast<int>(
                                                    func->expressionToken().source_location.row) - 1;
                    location.range.start.character = static_cast<int>(
                                                         func->expressionToken().source_location.col) - 1;
                    location.range.end.line = static_cast<int>(
                                                  func->expressionToken().source_location.row) - 1;
                    location.range.end.character = static_cast<int>(
                                                       func->expressionToken().source_location.col +
                                                       func->expressionToken().source_location.num_bytes) - 1;
                    result.emplace(std::move(location));
                }
            }
        } else if (auto methodCall = dynamic_cast<ast::MethodCallNode *>(node)) {
            auto funcName = methodCall->functionName();
            auto instanceType = methodCall->instanceNode()->expressionType();
            if (methodCall->instanceNode()->nodeType() == ast::NodeType::REFERENCE_ACCESS) {
                auto refAccess = dynamic_cast<const ast::ReferenceAccess *>(methodCall->instanceNode());
                instanceType = refAccess->accessNode()->expressionType();
                if (instanceType.has_value()) {
                    std::cerr << "Method call instance type: " << instanceType.value()->name() << "\n";
                }
                if (!instanceType) {
                    std::cerr << "Reference access node has no type information\n";
                    std::cerr << "NodeType: " << magic_enum::enum_name(refAccess->accessNode()->nodeType()) << "\n";

                    return result;
                }
            }
            if (!instanceType) {
                std::cerr << "Method call instance has no type information\n";
                std::cerr << "NodeType: " << magic_enum::enum_name(methodCall->instanceNode()->nodeType()) << "\n";
                if (instanceType.has_value()) {
                    std::cerr << "Method call instance type: " << instanceType.value()->name() << "\n";
                }
                return result;
            }
            if (auto refType = std::dynamic_pointer_cast<types::ReferenceType>(instanceType.value())) {
                instanceType = refType->baseType();
            }
            if (auto structType = std::dynamic_pointer_cast<types::VariableTypeWithMethods>(instanceType.value())) {
                bool methodFound = false;
                for (const auto &method: structType->methods()) {
                    if (method->functionName() == funcName) {
                        bool allParamsMatch = true;
                        for (size_t i = 1; i < method->args().size(); ++i) {
                            if (!method->args()[i].type) {
                                allParamsMatch = false;
                                break;
                            }
                            if (methodCall->args()[i - 1]->expressionType() == nullptr || !methodCall->args()[i - 1]->
                                expressionType() ||
                                methodCall->args()[i - 1]->expressionType().value()->name() !=
                                method->args()[i].type.value()->name()) {
                                allParamsMatch = false;
                                break;
                            }
                        }
                        if (!allParamsMatch) {
                            continue;
                        }


                        std::cerr << "Found method definition for " << funcName << " in struct " << structType->name()
                                << "\n";
                        lsp::Location location;
                        location.uri = toUri(
                            method->expressionToken().source_location.filename);
                        location.range.start.line = static_cast<int>(
                                                        method->expressionToken().source_location.row) - 1;
                        location.range.start.character = static_cast<int>(
                                                             method->expressionToken().source_location.col) - 1;
                        location.range.end.line = static_cast<int>(
                                                      method->expressionToken().source_location.row) - 1;
                        location.range.end.character = static_cast<int>(
                                                           method->expressionToken().source_location.col
                                                           +
                                                           method->expressionToken().source_location.
                                                           num_bytes) - 1;
                        result.emplace(std::move(location));
                        // methodFound = true;
                        // break;
                    }
                }
                // if (methodFound)
                //     return result;
            }
        } else if (auto fieldAccess = dynamic_cast<ast::FieldAccess *>(node)) {
            auto fieldName = fieldAccess->fieldName().lexical();
            if (!fieldAccess->structType()) {
                std::cerr << "Method call instance has no type information\n";
                std::cerr << "NodeType: " << magic_enum::enum_name(methodCall->instanceNode()->nodeType()) << "\n";

                return result;
            }
            std::shared_ptr<types::VariableType> type = fieldAccess->structType().value();

            if (auto refType = std::dynamic_pointer_cast<types::ReferenceType>(fieldAccess->structType().value())) {
                type = refType->baseType();
            }
            auto typeDecl = parseResult.module->getDeclarationByType(type);
            ast::StructDeclaration *structDecl = nullptr;
            if (typeDecl) {
                if (auto _structDecl = dynamic_cast<ast::StructDeclaration *>(typeDecl.value())) {
                    structDecl = _structDecl;
                }
            } else {
                std::cerr << "No type declaration found for field access struct type: " << fieldAccess->structType().
                        value()->name() << "\n";
                return result;
            }
            if (structDecl) {
                bool methodFound = false;
                for (const auto &field: structDecl->fields()) {
                    if (field.name.lexical() == fieldName) {
                        std::cerr << "Found field declaration for " << fieldName << " in struct " << structDecl->
                                expressionToken().lexical()
                                << "\n";
                        lsp::Location location;
                        location.uri = toUri(
                            field.name.source_location.filename);
                        location.range.start.line = static_cast<int>(
                                                        field.name.source_location.row) - 1;
                        location.range.start.character = static_cast<int>(
                                                             field.name.source_location.col) - 1;
                        location.range.end.line = static_cast<int>(
                                                      field.name.source_location.row) - 1;
                        location.range.end.character = static_cast<int>(
                                                           field.name.source_location.col
                                                           +
                                                           field.name.source_location.
                                                           num_bytes) - 1;
                        result.emplace(std::move(location));
                        // methodFound = true;
                        // break;
                    }
                }
                // if (methodFound)
                //     return result;
            }
        } else {
            auto varName = node->expressionToken();
            if (parent) {
                if (auto function = dynamic_cast<ast::FunctionDefinition *>(parent)) {
                    if (auto varDefinition = function->getVariableDefinition(varName)) {
                        std::cerr << "Found variable definition for " << varName.lexical() << "\n";
                        lsp::Location location;
                        location.uri = toUri(
                            varDefinition.value()->expressionToken().source_location.filename);
                        location.range.start.line = static_cast<int>(
                                                        varDefinition.value()->expressionToken().
                                                        source_location
                                                        .row) -
                                                    1;
                        location.range.start.character = static_cast<int>(
                                                             varDefinition.value()->expressionToken().
                                                             source_location.
                                                             col) - 1;
                        location.range.end.line = static_cast<int>(
                                                      varDefinition.value()->expressionToken().
                                                      source_location.
                                                      row) - 1;
                        location.range.end.character = static_cast<int>(
                                                           varDefinition.value()->expressionToken().
                                                           source_location.col
                                                           +
                                                           varDefinition.value()->expressionToken().
                                                           source_location.
                                                           num_bytes) - 1;
                        result.emplace(std::move(location));
                    }
                    for (const auto &param: function->args()) {
                        if (param.name.lexical() == varName.lexical()) {
                            std::cerr << "Found argument definition for " << varName.lexical() << "\n";
                            lsp::Location location;
                            location.uri = toUri(param.name.source_location.filename);
                            location.range.start.line = static_cast<int>(
                                                            param.name.source_location.row) - 1;
                            location.range.start.character = static_cast<int>(
                                                                 param.name.source_location.col) - 1;
                            location.range.end.line = static_cast<int>(
                                                          param.name.source_location.row) - 1;
                            location.range.end.character = static_cast<int>(
                                                               param.name.source_location.col +
                                                               param.name.source_location.num_bytes) - 1;
                            result.emplace(std::move(location));
                        }
                    }
                }
            }
        }
    } else {
        std::cerr << "node not found for token: " << foundToken->lexical() << "\n";
        result = nullptr;
    }

    return result;
}
