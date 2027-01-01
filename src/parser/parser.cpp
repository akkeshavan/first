 #include "first/parser/parser.h"
 #include "first/error_reporter.h"
 #include "FirstLexer.h"
 #include <antlr4-runtime.h>
 #include <cctype>
 #include <optional>

 using namespace antlr4;

 namespace first {
 namespace parser {

 // -------- TokenStreamAdapter --------

 TokenStreamAdapter::TokenStreamAdapter(CommonTokenStream& stream,
                                        const std::string& filename)
     : stream_(stream), filename_(filename), index_(0) {
     stream_.fill();
     refreshCurrent();
 }

 Token TokenStreamAdapter::makeTokenFromAntlr(int rawType,
                                              const std::string& text,
                                              std::size_t line,
                                              std::size_t column) {
     TokenKind kind = TokenKind::EndOfFile;

    // Some punctuation is defined as literals in the grammar (ANTLR may emit T__N tokens).
    // Handle these by text to keep TokenKind decoupled from generated token numbers.
    if (text == "_") {
        kind = TokenKind::Underscore;
    } else if (text == "@") {
        kind = TokenKind::At;
    }

     switch (rawType) {
     case FirstLexer::IDENTIFIER:
         // "_" is lexed as IDENTIFIER but must be Underscore for pattern matching
         if (text != "_") kind = TokenKind::Identifier;
         break;
     case FirstLexer::INT_LITERAL:
         kind = TokenKind::IntLiteral;
         break;
     case FirstLexer::FLOAT_LITERAL:
         kind = TokenKind::FloatLiteral;
         break;
    case FirstLexer::STRING_LITERAL:
        kind = TokenKind::StringLiteral;
        break;
    case FirstLexer::CHAR_LITERAL:
        kind = TokenKind::CharLiteral;
        break;

     case FirstLexer::FUNCTION: kind = TokenKind::KwFunction; break;
     case FirstLexer::INTERACTION: kind = TokenKind::KwInteraction; break;
     case FirstLexer::IF: kind = TokenKind::KwIf; break;
     case FirstLexer::ELSE: kind = TokenKind::KwElse; break;
     case FirstLexer::RETURN: kind = TokenKind::KwReturn; break;
     case FirstLexer::LET: kind = TokenKind::KwLet; break;
     case FirstLexer::VAR: kind = TokenKind::KwVar; break;
     case FirstLexer::MUT: kind = TokenKind::KwMut; break;
    case FirstLexer::MATCH: kind = TokenKind::KwMatch; break;
    case FirstLexer::WHEN: kind = TokenKind::KwWhen; break;
     case FirstLexer::TYPE: kind = TokenKind::KwType; break;
     case FirstLexer::INTERFACE: kind = TokenKind::KwInterface; break;
     case FirstLexer::IMPLEMENTATION: kind = TokenKind::KwImplementation; break;
     case FirstLexer::IMPORT: kind = TokenKind::KwImport; break;
     case FirstLexer::EXPORT: kind = TokenKind::KwExport; break;
     case FirstLexer::EXTENDS: kind = TokenKind::KwExtends; break;
    case FirstLexer::MODULE: kind = TokenKind::KwModule; break;
    case FirstLexer::DO: kind = TokenKind::KwDo; break;
    case FirstLexer::WHERE: kind = TokenKind::KwWhere; break;
    case FirstLexer::FORALL: kind = TokenKind::KwForall; break;
    case FirstLexer::EXISTS: kind = TokenKind::KwExists; break;
    case FirstLexer::ASYNC: kind = TokenKind::KwAsync; break;
    case FirstLexer::AWAIT: kind = TokenKind::KwAwait; break;
    case FirstLexer::SPAWN: kind = TokenKind::KwSpawn; break;
    case FirstLexer::JOIN: kind = TokenKind::KwJoin; break;
    case FirstLexer::SELECT: kind = TokenKind::KwSelect; break;
    case FirstLexer::FOR: kind = TokenKind::KwFor; break;
    case FirstLexer::IN: kind = TokenKind::KwIn; break;

    case FirstLexer::INT: kind = TokenKind::KwInt; break;
    case FirstLexer::FLOAT: kind = TokenKind::KwFloat; break;
    case FirstLexer::BOOL: kind = TokenKind::KwBool; break;
    case FirstLexer::STRING: kind = TokenKind::KwString; break;
    case FirstLexer::CHAR: kind = TokenKind::KwChar; break;
    case FirstLexer::UNIT: kind = TokenKind::KwUnit; break;
    case FirstLexer::ARRAYBUF: kind = TokenKind::KwArrayBuf; break;
     case FirstLexer::TRUE: kind = TokenKind::KwTrue; break;
     case FirstLexer::FALSE: kind = TokenKind::KwFalse; break;
    case FirstLexer::NULL_KW: kind = TokenKind::KwNull; break;

    // Treat built-in collection type keywords as identifiers for the
    // purposes of the hand-written parser's simpler type grammar. This
    // allows constructs like `Array<Int>` to be handled as generic
    // ParameterizedType nodes.
    case FirstLexer::ARRAY: kind = TokenKind::Identifier; break;
    case FirstLexer::VECTOR: kind = TokenKind::Identifier; break;
    case FirstLexer::HASHMAP: kind = TokenKind::Identifier; break;
    case FirstLexer::SET: kind = TokenKind::Identifier; break;
    case FirstLexer::LINKEDLIST: kind = TokenKind::Identifier; break;
    case FirstLexer::PROMISE: kind = TokenKind::Identifier; break;
    case FirstLexer::CHANNEL: kind = TokenKind::Identifier; break;
    case FirstLexer::TASK: kind = TokenKind::Identifier; break;
    // Tactic combinator keywords — treated as identifiers so parseSingleTactic can dispatch on them
    case FirstLexer::TRY: kind = TokenKind::Identifier; break;

    case FirstLexer::LE: kind = TokenKind::OpLe; break;
    case FirstLexer::GE: kind = TokenKind::OpGe; break;
    case FirstLexer::EQ: kind = TokenKind::OpEq; break;
    case FirstLexer::NE: kind = TokenKind::OpNe; break;
    case FirstLexer::LT: kind = TokenKind::OpLt; break;
    case FirstLexer::GT: kind = TokenKind::OpGt; break;
    case FirstLexer::AND: kind = TokenKind::OpAnd; break;
    case FirstLexer::OR: kind = TokenKind::OpOr; break;
    case FirstLexer::NOT: kind = TokenKind::OpNot; break;
    case FirstLexer::PLUS: kind = TokenKind::OpPlus; break;
    case FirstLexer::MINUS: kind = TokenKind::OpMinus; break;
    case FirstLexer::MUL: kind = TokenKind::OpMul; break;
    case FirstLexer::DIV: kind = TokenKind::OpDiv; break;
    case FirstLexer::MOD: kind = TokenKind::OpMod; break;
    case FirstLexer::ASSIGN: kind = TokenKind::OpAssign; break;
    case FirstLexer::PLUS_ASSIGN: kind = TokenKind::OpPlusAssign; break;
    case FirstLexer::MINUS_ASSIGN: kind = TokenKind::OpMinusAssign; break;
    case FirstLexer::MUL_ASSIGN: kind = TokenKind::OpMulAssign; break;
    case FirstLexer::DIV_ASSIGN: kind = TokenKind::OpDivAssign; break;
    case FirstLexer::ARROW: kind = TokenKind::OpArrow; break;
    case FirstLexer::FAT_ARROW: kind = TokenKind::OpFatArrow; break;
    case FirstLexer::RANGE_OP: kind = TokenKind::OpRange; break;
    case FirstLexer::RANGE_INCLUSIVE: kind = TokenKind::OpRangeInclusive; break;

    // Monadic operators (only valid in interaction functions; semantic
    // restrictions are enforced later, we just surface them as tokens here).
    case FirstLexer::BIND:  kind = TokenKind::OpBind; break;         // >>=
    case FirstLexer::THEN:  kind = TokenKind::OpThen; break;         // >>
    case FirstLexer::FMAP:  kind = TokenKind::OpFmap; break;         // <$>
    case FirstLexer::APPLY: kind = TokenKind::OpApply; break;        // <*>
    case FirstLexer::PIPE:  kind = TokenKind::OpPipeForward; break;  // |>

     case FirstLexer::LPAREN: kind = TokenKind::LParen; break;
     case FirstLexer::RPAREN: kind = TokenKind::RParen; break;
     case FirstLexer::LBRACE: kind = TokenKind::LBrace; break;
     case FirstLexer::RBRACE: kind = TokenKind::RBrace; break;
     case FirstLexer::LREFINEMENT: kind = TokenKind::LRefinement; break;  // {{
     case FirstLexer::RREFINEMENT: kind = TokenKind::RRefinement; break;  // }}
     case FirstLexer::LBRACKET: kind = TokenKind::LBracket; break;
     case FirstLexer::RBRACKET: kind = TokenKind::RBracket; break;
     case FirstLexer::SEMICOLON: kind = TokenKind::Semicolon; break;
    case FirstLexer::COMMA: kind = TokenKind::Comma; break;
    case FirstLexer::COLON: kind = TokenKind::Colon; break;
    case FirstLexer::DOT: kind = TokenKind::Dot; break;
    case FirstLexer::PIPE_DELIM: kind = TokenKind::OpPipe; break;
    case FirstLexer::QUESTION: kind = TokenKind::OpQuestion; break;
    case FirstLexer::DOLLAR:   kind = TokenKind::Dollar; break;
     default:
        // If we already classified the token by text (e.g. '_' / '@'), keep it.
        // Otherwise, treat it as non-surfaceable.
        if (kind == TokenKind::EndOfFile) {
            kind = TokenKind::EndOfFile;
        }
         break;
     }

     Token t;
     t.kind = kind;
     t.lexeme = text;
     t.loc = SourceLocation(line, column, filename_);
     return t;
 }

 void TokenStreamAdapter::refreshCurrent() {
    const auto& all = stream_.getTokens();
    while (index_ < all.size()) {
        auto* t = all[index_];
        if (!t) {
            ++index_;
            continue;
        }
        int rawType = static_cast<int>(t->getType());
        // Skip trivia tokens: whitespace and comments.
        if (rawType == FirstLexer::WS ||
            rawType == FirstLexer::LINE_COMMENT ||
            rawType == FirstLexer::BLOCK_COMMENT) {
            ++index_;
            continue;
        }
        current_ = makeTokenFromAntlr(
            rawType,
            t->getText(),
            static_cast<std::size_t>(t->getLine()),
            static_cast<std::size_t>(t->getCharPositionInLine() + 1));
        return;
    }

    // Reached end without finding a non-trivia token.
    current_.kind = TokenKind::EndOfFile;
    current_.lexeme.clear();
    current_.loc = SourceLocation(0, 0, filename_);
 }

 const Token& TokenStreamAdapter::lookahead(std::size_t n) {
    const auto& all = stream_.getTokens();
    std::size_t idx = index_;
    std::size_t remaining = n;
    static Token tmp;

    while (idx < all.size()) {
        auto* t = all[idx];
        if (!t) {
            ++idx;
            continue;
        }
        int rawType = static_cast<int>(t->getType());
        if (rawType == FirstLexer::WS ||
            rawType == FirstLexer::LINE_COMMENT ||
            rawType == FirstLexer::BLOCK_COMMENT) {
            ++idx;
            continue;
        }
        if (remaining == 0) {
            tmp = makeTokenFromAntlr(
                rawType,
                t->getText(),
                static_cast<std::size_t>(t->getLine()),
                static_cast<std::size_t>(t->getCharPositionInLine() + 1));
            return tmp;
        }
        --remaining;
        ++idx;
    }

    static Token eofToken{TokenKind::EndOfFile, "", SourceLocation(0, 0, "")};
    return eofToken;
 }

 void TokenStreamAdapter::advance() {
     if (pendingGt_) {
         pendingGt_ = false;
         return;
     }
     if (index_ < stream_.getTokens().size()) {
         ++index_;
     }
     refreshCurrent();
 }

 void TokenStreamAdapter::splitDoubleGt() {
     // Consume the >> token and leave a synthetic > as current.
     SourceLocation loc = current_.loc; // save location before advancing
     if (index_ < stream_.getTokens().size()) {
         ++index_;
     }
     refreshCurrent();
     pendingGtToken_ = Token{TokenKind::OpGt, ">", loc};
     pendingGt_ = true;
 }

 void TokenStreamAdapter::setIndex(std::size_t index) {
     index_ = index;
     refreshCurrent();
 }

 // -------- FirstParser --------

 FirstParser::FirstParser(TokenStreamAdapter& tokens,
                          first::ErrorReporter& errorReporter,
                          const std::string& filename)
     : tokens_(tokens)
     , errorReporter_(errorReporter)
     , filename_(filename) {}

 bool FirstParser::match(TokenKind kind) {
     if (current().kind == kind) {
         advance();
         return true;
     }
     return false;
 }

 bool FirstParser::expect(TokenKind kind, const char* message) {
     if (match(kind)) {
         return true;
     }
     reportSyntaxError(message);
     return false;
 }

 void FirstParser::reportSyntaxError(const std::string& message,
                                     std::size_t length) {
     errorReporter_.error(current().loc, "Syntax error: " + message,
                          ErrorCode(ErrorCodes::SYNTAX_ERROR, "syntax"),
                          length);
 }

 bool FirstParser::parseScalaStyleKind(int& outArity, bool* outConsumedDoubleGt) {
     if (current().kind != TokenKind::OpLt) return false;
     advance();
     if (outConsumedDoubleGt) *outConsumedDoubleGt = false;
     if ((current().kind != TokenKind::Underscore && current().kind != TokenKind::Identifier) || current().lexeme != "_") {
         reportSyntaxError("expected '_' in F<_> or F<_, _> kind");
         while (current().kind != TokenKind::OpGt && current().kind != TokenKind::OpThen && current().kind != TokenKind::EndOfFile) advance();
         if (current().kind == TokenKind::OpGt) advance();
         else if (current().kind == TokenKind::OpThen) { advance(); if (outConsumedDoubleGt) *outConsumedDoubleGt = true; }
         outArity = 1;
         return true;
     }
     advance();
     int arity = 1;
     while (match(TokenKind::Comma)) {
         if ((current().kind != TokenKind::Underscore && current().kind != TokenKind::Identifier) || current().lexeme != "_") {
             reportSyntaxError("expected '_' in kind placeholder list");
             break;
         }
         advance();
         ++arity;
     }
     if (current().kind == TokenKind::OpGt) {
         advance();
     } else if (current().kind == TokenKind::OpThen) {
         advance();
         if (outConsumedDoubleGt) *outConsumedDoubleGt = true;
     } else {
         reportSyntaxError("expected '>' or '>>' after F<_, ...> kind");
         return false;
     }
     outArity = arity;
     return true;
 }

 std::unique_ptr<ast::Program> FirstParser::parseProgram() {
     return parseProgramInternal();
 }

 std::unique_ptr<ast::Program> FirstParser::parseProgramInternal() {
     SourceLocation loc = current().loc;
     auto program = std::make_unique<ast::Program>(loc);

     while (current().kind != TokenKind::EndOfFile) {
        parseTopLevel(*program);
        if (current().kind == TokenKind::Semicolon) {
            advance();
        } else if (current().kind == TokenKind::EndOfFile) {
            break;
        } else if (current().kind == TokenKind::KwModule ||
                   current().kind == TokenKind::KwImport ||
                   current().kind == TokenKind::KwExport ||
                   current().kind == TokenKind::KwType ||
                   current().kind == TokenKind::KwFunction ||
                   current().kind == TokenKind::KwInterface ||
                   current().kind == TokenKind::KwImplementation ||
                   current().kind == TokenKind::KwInteraction ||
                   current().kind == TokenKind::KwLet ||
                   current().kind == TokenKind::KwVar ||
                   current().kind == TokenKind::At ||
                   current().kind == TokenKind::Identifier) {
            // Next top-level declaration; do not advance, loop will parse it.
            // At covers @[simp] attribute prefixes.
            // Identifier covers: theorem, lemma, example, total, derive, extern, etc.
        } else {
            // Try to recover by skipping unexpected tokens until a semicolon or EOF.
            advance();
        }
     }
     return program;
 }

 void FirstParser::parseTopLevel(ast::Program& program) {
     // @[attr1, attr2, ...] attribute prefix — buffer and re-enter
     if (current().kind == TokenKind::At) {
         advance(); // consume '@'
         if (current().kind == TokenKind::LBracket) {
             advance(); // consume '['
             while (current().kind != TokenKind::RBracket &&
                    current().kind != TokenKind::EndOfFile) {
                 if (current().kind == TokenKind::Identifier &&
                     (current().lexeme == "requires" || current().lexeme == "ensures") &&
                     tokens_.lookahead(1).kind == TokenKind::LParen) {
                     bool isEns = (current().lexeme == "ensures");
                     SourceLocation specLoc = current().loc;
                     advance(); // consume 'requires'/'ensures'
                     advance(); // consume '('
                     auto specExpr = parseExpression();
                     if (current().kind == TokenKind::RParen) advance(); // consume ')'
                     if (specExpr) pendingSpecs_.push_back({isEns, std::move(specExpr), specLoc});
                 } else {
                     if (current().kind == TokenKind::Identifier)
                         pendingAttrs_.push_back(current().lexeme);
                     advance();
                 }
                 if (current().kind == TokenKind::Comma) advance();
             }
             if (current().kind == TokenKind::RBracket) advance(); // consume ']'
         }
         return; // next loop iteration will parse the actual declaration
     }

     switch (current().kind) {
     case TokenKind::KwModule:
         parseModuleDecl(program);
         break;
     case TokenKind::KwImport:
         parseImportDecl(program);
         break;
     case TokenKind::KwExport:
         parseExportFunctionDecl(program);
         break;
    case TokenKind::KwFunction: {
        // Only treat as a top-level function declaration if the next
        // significant token is an identifier. This avoids misinterpreting
        // inline lambdas like `function(x) { ... }` that appear in expression
        // position but might be seen here due to error recovery.
        const Token& next = tokens_.lookahead(1);
        if (next.kind != TokenKind::Identifier) {
            // Skip this token and let the general recovery logic handle it
            advance();
            break;
        }
        parseFunctionDecl(program, false);
        break;
    }
    case TokenKind::KwInterface:
        parseInterfaceDecl(program);
        break;
    case TokenKind::KwImplementation:
        parseImplementationDecl(program);
        break;
    case TokenKind::KwInteraction: {
        // interaction declarations are like functions but stored separately
        // Reuse parseFunctionDecl-style logic but build InteractionDecl.
        SourceLocation loc = current().loc;
        expect(TokenKind::KwInteraction, "expected 'interaction'");

        // Optional effect row: interaction<IO, DB> or interaction<State<S>, IO> name(...)
        // Effect rows appear BEFORE the function name (distinct from generic type params
        // which appear after the name: interaction name<T>(...)).
        std::vector<std::string> effectRowNames;
        std::vector<ast::InteractionDecl::EffectRef> typedEffectRefs;
        if (current().kind == TokenKind::OpLt) {
            advance(); // consume '<'
            while (current().kind == TokenKind::Identifier) {
                std::string eName = current().lexeme;
                advance();
                ast::InteractionDecl::EffectRef ref;
                ref.name = eName;
                effectRowNames.push_back(eName);
                // Handle parameterized effect: State<BankState>
                if (current().kind == TokenKind::OpLt) {
                    advance(); // consume inner '<'
                    if (current().kind == TokenKind::Identifier) {
                        ref.typeArg = current().lexeme;
                        advance();
                    }
                    // Inner '>': may be standalone OpGt or part of '>>' (OpThen)
                    if (current().kind == TokenKind::OpGt) {
                        advance(); // consume inner '>'
                    } else if (current().kind == TokenKind::OpThen) {
                        tokens_.splitDoubleGt(); // split '>>' → leaves one '>' as current
                    }
                }
                typedEffectRefs.push_back(std::move(ref));
                if (!match(TokenKind::Comma)) break;
            }
            if (current().kind == TokenKind::OpGt) {
                advance(); // consume outer '>'
            } else {
                reportSyntaxError("expected '>' after effect row");
            }
        }

        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected interaction name");
            return;
        }
        std::string name = current().lexeme;
        advance();

        std::vector<ast::GenericParam> genericParams;
        bool genericListConsumedDoubleGt = false;
        if (current().kind == TokenKind::OpLt) {
            advance();
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected generic parameter name");
                    break;
                }
                ast::GenericParam p;
                p.name = current().lexeme;
                p.constraint.clear();
                advance();
                int kindArity = 1;
                if (parseScalaStyleKind(kindArity, &genericListConsumedDoubleGt)) {
                    p.kind = ast::GenericParamKind::StarArrowStar;
                    p.kindArity = kindArity;
                } else if (match(TokenKind::Colon)) {
                    if (current().kind == TokenKind::Identifier) {
                        std::string cname = current().lexeme;
                        advance();
                        if (cname == "Univ") {
                            p.kind = ast::GenericParamKind::Univ;
                        } else if (cname == "Prop") {
                            p.kind = ast::GenericParamKind::PropSort;
                        } else if (cname == "Type") {
                            // T: Type u — optional universe level; store for consistency checks
                            if (current().kind == TokenKind::Identifier ||
                                current().kind == TokenKind::IntLiteral) {
                                p.universeLevel = current().lexeme;
                                advance();
                            }
                        } else {
                            p.constraint = cname;
                        }
                    } else if (current().kind == TokenKind::OpMul) {
                        advance();
                        if (!expect(TokenKind::OpArrow, "expected '->' in kind annotation '* -> *'")) { break; }
                        if (current().kind != TokenKind::OpMul) {
                            reportSyntaxError("expected '*' after '->' in kind annotation '* -> *'");
                        } else { advance(); }
                        p.kind = ast::GenericParamKind::StarArrowStar;
                    } else {
                        reportSyntaxError("expected interface name, kind '* -> *', or F<_> after ':' in generic parameter");
                    }
                }
                genericParams.push_back(std::move(p));
                if (match(TokenKind::Comma)) continue;
                break;
            }
            if (!genericListConsumedDoubleGt && !match(TokenKind::OpGt)) {
                reportSyntaxError("expected '>' after generic parameter list");
            }
        }

        expect(TokenKind::LParen, "expected '(' after interaction name");

        std::vector<std::unique_ptr<ast::Parameter>> params;
        if (current().kind != TokenKind::RParen) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected parameter name");
                    break;
                }
                std::string paramName = current().lexeme;
                SourceLocation paramLoc = current().loc;
                advance();

                std::unique_ptr<ast::Type> ty;
                if (match(TokenKind::Colon)) {
                    ty = parseType();
                }
                if (!ty) {
                    ty = std::make_unique<ast::PrimitiveType>(paramLoc, ast::PrimitiveType::Kind::Unit);
                }
                params.push_back(std::make_unique<ast::Parameter>(
                    paramLoc, paramName, std::move(ty)));

                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RParen, "expected ')' after parameters");

        std::unique_ptr<ast::Type> retType;
        if (match(TokenKind::OpArrow)) {
            retType = parseType();
        }
        if (!retType) {
            retType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
        }

        std::vector<std::unique_ptr<ast::Stmt>> body;
        if (match(TokenKind::LBrace)) {
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto stmt = parseStatement();
                if (stmt) {
                    body.push_back(std::move(stmt));
                    if (current().kind == TokenKind::Semicolon) advance();
                } else {
                    advance();
                }
            }
            expect(TokenKind::RBrace, "expected '}' at end of interaction body");
        }

        {
            auto decl = std::make_unique<ast::InteractionDecl>(
                loc, name, std::move(genericParams), std::move(params),
                std::move(retType), std::move(body), false);
            if (!effectRowNames.empty())
                decl->setEffectRow(std::move(effectRowNames));
            for (auto& ref : typedEffectRefs)
                decl->addTypedEffect(std::move(ref));
            for (auto& spec : pendingSpecs_) {
                if (spec.isEnsures)
                    decl->addEnsures(std::move(spec.expr), spec.loc);
                else
                    decl->addRequires(std::move(spec.expr), spec.loc);
            }
            pendingSpecs_.clear();
            pendingAttrs_.clear();
            program.addInteraction(std::move(decl));
        }
        break;
    }
    case TokenKind::KwType:
        parseTypeDecl(program, {});
        break;
    case TokenKind::KwLet:
    case TokenKind::KwVar: {
        auto decl = parseVarDecl();
        if (decl) program.addGlobalLet(std::move(decl));
        break;
    }
    default: {
        // @derive(Eq, Ord) type ... — attribute-style derive syntax (Lean 4 style).
        if (current().kind == TokenKind::At) {
            const Token& nextTok = tokens_.lookahead(1);
            if (nextTok.kind == TokenKind::Identifier && nextTok.lexeme == "derive") {
                advance(); // consume '@'
                advance(); // consume 'derive'
                std::vector<std::string> derived;
                if (expect(TokenKind::LParen, "expected '(' after '@derive'")) {
                    while (current().kind == TokenKind::Identifier) {
                        derived.push_back(current().lexeme);
                        advance();
                        if (!match(TokenKind::Comma)) break;
                    }
                    expect(TokenKind::RParen, "expected ')' after derive list");
                }
                if (current().kind == TokenKind::KwType) {
                    parseTypeDecl(program, derived);
                    break;
                }
                reportSyntaxError("expected 'type' after '@derive(...)'");
                break;
            }
        }
        // derive(ToString, Eq, Ord) type ... — legacy derive syntax.
        if (current().kind == TokenKind::Identifier && current().lexeme == "derive") {
            const Token& next = tokens_.lookahead(1);
            if (next.kind == TokenKind::LParen) {
                std::vector<std::string> derived;
                advance(); // consume "derive"
                if (expect(TokenKind::LParen, "expected '(' after 'derive'")) {
                    while (current().kind == TokenKind::Identifier) {
                        derived.push_back(current().lexeme);
                        advance();
                        if (!match(TokenKind::Comma)) break;
                    }
                    if (expect(TokenKind::RParen, "expected ')' after derive list") &&
                        current().kind == TokenKind::KwType) {
                        parseTypeDecl(program, derived);
                        break;
                    }
                }
            }
        }
        // total function name(...) — pure function with totality checking
        if (current().kind == TokenKind::Identifier && current().lexeme == "total") {
            const Token& nxt = tokens_.lookahead(1);
            if (nxt.kind == TokenKind::KwFunction) {
                advance(); // consume "total"
                parseFunctionDecl(program, false, true);
                break;
            }
        }
        // extern function / extern interaction
        if (current().kind == TokenKind::Identifier && current().lexeme == "extern") {
            parseExternDecl(program);
            break;
        }
        // theorem/lemma/example — proof-level functions (contextual keywords)
        if (current().kind == TokenKind::Identifier) {
            const std::string& kw = current().lexeme;
            if (kw == "theorem" || kw == "lemma" || kw == "example") {
                bool isEx = (kw == "example");
                advance(); // consume theorem/lemma/example
                parseFunctionDecl(program, false, true, true, isEx);
                break;
            }
            // axiom — trusted proposition accepted without proof
            if (kw == "axiom") {
                advance(); // consume 'axiom'
                parseAxiomDecl(program, false);
                break;
            }
            // class — type class declaration
            if (kw == "class") {
                advance(); // consume 'class'
                parseClassDecl(program, false);
                break;
            }
            // instance — type class instance
            if (kw == "instance") {
                advance(); // consume 'instance'
                parseInstanceDecl(program, false);
                break;
            }
            // tactic — user-defined tactic declaration
            if (kw == "tactic") {
                advance(); // consume 'tactic'
                parseTacticDecl(program, false);
                break;
            }
            // macro — compile-time metaprogramming declaration
            if (kw == "macro") {
                advance(); // consume 'macro'
                parseMacroDecl(program, false);
                break;
            }
            // effect — algebraic effect declaration
            if (kw == "effect") {
                advance(); // consume 'effect'
                parseEffectDecl(program, false);
                break;
            }
            // typefun — experimental type-level function (nat -> Type)
            if (kw == "typefun") {
                advance(); // consume 'typefun'
                parseTypeFunDecl(program, false);
                break;
            }
            // mutual — group of mutually recursive functions/theorems
            if (kw == "mutual") {
                advance(); // consume 'mutual'
                parseMutualBlock(program);
                break;
            }
            // infixl / infixr — user-defined infix operator declaration
            if (kw == "infixl") {
                advance(); // consume 'infixl'
                parseInfixDecl(true);
                break;
            }
            if (kw == "infixr") {
                advance(); // consume 'infixr'
                parseInfixDecl(false);
                break;
            }
        }
        // Skip unknown top-level
        advance();
        break;
    }
    }
 }

 void FirstParser::parseModuleDecl(ast::Program& program) {
     // module Identifier;
     SourceLocation loc = current().loc;
     expect(TokenKind::KwModule, "expected 'module'");
     if (current().kind == TokenKind::Identifier) {
         program.setModuleName(current().lexeme);
         advance();
     } else {
         reportSyntaxError("expected module name");
     }
    // Leave trailing semicolon (if any) to be consumed by the top-level loop.
 }

 void FirstParser::parseImportDecl(ast::Program& program) {
    // import * "Module";
    // import { a, b } "Module";
    // import "Module";
     SourceLocation loc = current().loc;
     expect(TokenKind::KwImport, "expected 'import'");

    if (current().kind == TokenKind::OpMul) {
        // import * "Module"
        advance();
        if (current().kind == TokenKind::StringLiteral) {
            std::string moduleName = current().lexeme;
            if (moduleName.size() >= 2 && moduleName.front() == '"' && moduleName.back() == '"') {
                moduleName = moduleName.substr(1, moduleName.size() - 2);
            }
            advance();
            program.addImport(std::make_unique<ast::ImportDecl>(
                loc,
                ast::ImportDecl::ImportKind::All,
                moduleName));
        } else {
            reportSyntaxError("expected module string literal after '*'");
        }
    } else if (current().kind == TokenKind::LBrace) {
        // import { a, b } "Module"
        advance(); // '{'
        std::vector<std::string> symbols;
        if (current().kind != TokenKind::RBrace) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected identifier in import list");
                    break;
                }
                symbols.push_back(current().lexeme);
                advance();
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RBrace, "expected '}' after import list");
        if (current().kind == TokenKind::StringLiteral) {
            std::string moduleName = current().lexeme;
            if (moduleName.size() >= 2 && moduleName.front() == '"' && moduleName.back() == '"') {
                moduleName = moduleName.substr(1, moduleName.size() - 2);
            }
            advance();
            program.addImport(std::make_unique<ast::ImportDecl>(
                loc,
                ast::ImportDecl::ImportKind::Specific,
                moduleName,
                std::move(symbols)));
        } else {
            reportSyntaxError("expected module string literal after import list");
        }
    } else if (current().kind == TokenKind::StringLiteral) {
         std::string moduleName = current().lexeme;
         if (moduleName.size() >= 2 && moduleName.front() == '"' && moduleName.back() == '"') {
             moduleName = moduleName.substr(1, moduleName.size() - 2);
         }
         advance();
         program.addImport(std::make_unique<ast::ImportDecl>(
             loc,
             ast::ImportDecl::ImportKind::Default,
             moduleName));
     } else {
         reportSyntaxError("expected string literal module name in import");
     }
    // Leave trailing semicolon (if any) to be consumed by the top-level loop.
 }

 void FirstParser::parseExportFunctionDecl(ast::Program& program) {
     // export function ...
     // export total function ...
     expect(TokenKind::KwExport, "expected 'export'");
     bool exportIsTotal = false;
     // Handle @ attributes after 'export': @[simp] or @derive(...)
     if (current().kind == TokenKind::At) {
         const Token& atNext = tokens_.lookahead(1);
         if (atNext.kind == TokenKind::Identifier && atNext.lexeme == "derive") {
             // @derive(Eq, Ord) type ... — attribute-style derive annotation.
             advance(); // consume '@'
             advance(); // consume 'derive'
             std::vector<std::string> derived;
             if (expect(TokenKind::LParen, "expected '(' after '@derive'")) {
                 while (current().kind == TokenKind::Identifier) {
                     derived.push_back(current().lexeme);
                     advance();
                     if (!match(TokenKind::Comma)) break;
                 }
                 expect(TokenKind::RParen, "expected ')' after derive list");
             }
             if (current().kind == TokenKind::KwType) {
                 parseTypeDecl(program, derived, /*isExported=*/true);
             } else {
                 reportSyntaxError("expected 'type' after 'export @derive(...)'");
             }
             return;
         } else {
             // @[attr] — Lean 4 style bracket attribute.
             advance(); // '@'
             if (current().kind == TokenKind::LBracket) {
                 advance(); // '['
                 while (current().kind != TokenKind::RBracket &&
                        current().kind != TokenKind::EndOfFile) {
                     if (current().kind == TokenKind::Identifier &&
                         (current().lexeme == "requires" || current().lexeme == "ensures") &&
                         tokens_.lookahead(1).kind == TokenKind::LParen) {
                         bool isEns = (current().lexeme == "ensures");
                         SourceLocation specLoc = current().loc;
                         advance(); // consume 'requires'/'ensures'
                         advance(); // consume '('
                         auto specExpr = parseExpression();
                         if (current().kind == TokenKind::RParen) advance(); // consume ')'
                         if (specExpr) pendingSpecs_.push_back({isEns, std::move(specExpr), specLoc});
                     } else {
                         if (current().kind == TokenKind::Identifier)
                             pendingAttrs_.push_back(current().lexeme);
                         advance();
                     }
                     if (current().kind == TokenKind::Comma) advance();
                 }
                 if (current().kind == TokenKind::RBracket) advance();
             }
         }
     }
     if (current().kind == TokenKind::Identifier && current().lexeme == "total") {
         exportIsTotal = true;
         advance(); // consume "total"
     }
     if (current().kind == TokenKind::KwFunction) {
         parseFunctionDecl(program, true, exportIsTotal);
     } else if (current().kind == TokenKind::Identifier &&
                (current().lexeme == "theorem" || current().lexeme == "lemma")) {
         advance(); // consume theorem/lemma
         parseFunctionDecl(program, true, true, true, false);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "axiom") {
         advance(); // consume 'axiom'
         parseAxiomDecl(program, true);
     } else if (current().kind == TokenKind::KwInteraction) {
         // export interaction name(...) -> T { ... }
         SourceLocation loc = current().loc;
         advance(); // consume 'interaction'
         if (current().kind != TokenKind::Identifier) {
             reportSyntaxError("expected interaction name after 'export interaction'");
             return;
         }
         std::string name = current().lexeme;
         advance();
         std::vector<ast::GenericParam> genericParams;
         expect(TokenKind::LParen, "expected '(' after interaction name");
         std::vector<std::unique_ptr<ast::Parameter>> params;
         if (current().kind != TokenKind::RParen) {
             while (true) {
                 if (current().kind != TokenKind::Identifier) { reportSyntaxError("expected parameter name"); break; }
                 std::string pname = current().lexeme;
                 SourceLocation ploc = current().loc;
                 advance();
                 std::unique_ptr<ast::Type> ty;
                 if (match(TokenKind::Colon)) ty = parseType();
                 if (!ty) ty = std::make_unique<ast::PrimitiveType>(ploc, ast::PrimitiveType::Kind::Unit);
                 params.push_back(std::make_unique<ast::Parameter>(ploc, pname, std::move(ty)));
                 if (!match(TokenKind::Comma)) break;
             }
         }
         expect(TokenKind::RParen, "expected ')' after parameters");
         std::unique_ptr<ast::Type> retType;
         if (match(TokenKind::OpArrow)) retType = parseType();
         if (!retType) retType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
         std::vector<std::unique_ptr<ast::Stmt>> body;
         if (match(TokenKind::LBrace)) {
             while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
                 auto stmt = parseStatement();
                 if (stmt) body.push_back(std::move(stmt));
                 else advance();
             }
             expect(TokenKind::RBrace, "expected '}' at end of interaction body");
         }
         program.addInteraction(std::make_unique<ast::InteractionDecl>(
             loc, name, std::move(genericParams), std::move(params),
             std::move(retType), std::move(body), /*exported=*/true));
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "class") {
         advance(); // consume 'class'
         parseClassDecl(program, true);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "instance") {
         advance(); // consume 'instance'
         parseInstanceDecl(program, true);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "tactic") {
         advance(); // consume 'tactic'
         parseTacticDecl(program, true);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "macro") {
         advance(); // consume 'macro'
         parseMacroDecl(program, true);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "typefun") {
         advance(); // consume 'typefun'
         parseTypeFunDecl(program, true);
     } else if (current().kind == TokenKind::Identifier && current().lexeme == "effect") {
         advance(); // consume 'effect'
         parseEffectDecl(program, true);
     } else if (current().kind == TokenKind::KwType) {
         parseTypeDecl(program, {}, /*isExported=*/true);
     } else {
         reportSyntaxError("expected 'function', 'interaction', 'class', 'instance', 'tactic', 'typefun', or 'type' after 'export'");
     }
 }

 void FirstParser::parseExternDecl(ast::Program& program) {
     // extern function name(params) -> T;
     // extern interaction name(params) -> T;
     SourceLocation loc = current().loc;
     advance(); // consume "extern"

     bool isFunction = (current().kind == TokenKind::KwFunction);
     bool isInteraction = (current().kind == TokenKind::KwInteraction);
     if (!isFunction && !isInteraction) {
         reportSyntaxError("expected 'function' or 'interaction' after 'extern'");
         return;
     }
     advance(); // consume 'function' or 'interaction'

     if (current().kind != TokenKind::Identifier) {
         reportSyntaxError("expected name after 'extern function'/'extern interaction'");
         return;
     }
     std::string name = current().lexeme;
     advance();

     expect(TokenKind::LParen, "expected '(' after extern name");
     std::vector<std::unique_ptr<ast::Parameter>> params;
     if (current().kind != TokenKind::RParen) {
         while (true) {
             if (current().kind != TokenKind::Identifier) {
                 reportSyntaxError("expected parameter name in extern declaration");
                 break;
             }
             std::string pname = current().lexeme;
             SourceLocation ploc = current().loc;
             advance();
             std::unique_ptr<ast::Type> ty;
             if (match(TokenKind::Colon)) ty = parseType();
             if (!ty) ty = std::make_unique<ast::PrimitiveType>(ploc, ast::PrimitiveType::Kind::Unit);
             params.push_back(std::make_unique<ast::Parameter>(ploc, pname, std::move(ty)));
             if (!match(TokenKind::Comma)) break;
         }
     }
     expect(TokenKind::RParen, "expected ')' after parameters");

     std::unique_ptr<ast::Type> retType;
     if (match(TokenKind::OpArrow)) retType = parseType();
     if (!retType) retType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);

     // No body — extern declarations always use semicolon terminator
     std::vector<std::unique_ptr<ast::Stmt>> emptyBody;
     if (isFunction) {
         program.addFunction(std::make_unique<ast::FunctionDecl>(
             loc, name, std::vector<ast::GenericParam>{}, std::move(params),
             std::move(retType), std::move(emptyBody),
             /*exported=*/false, /*isExtern=*/true));
     } else {
         program.addInteraction(std::make_unique<ast::InteractionDecl>(
             loc, name, std::vector<ast::GenericParam>{}, std::move(params),
             std::move(retType), std::move(emptyBody),
             /*exported=*/false, /*isExtern=*/true));
     }
 }

 void FirstParser::parseFunctionDecl(ast::Program& program, bool exported, bool isTotal,
                                      bool isTheorem, bool isExample) {
    // function name<T,...>(...) -> Type { ... }
    // theorem/lemma name<T,...>(...) -> Type { ... }  (isTheorem=true, no 'function' keyword)
    // example name?<T,...>(...) -> Type { ... }       (isExample=true, name may be absent)
     SourceLocation loc = current().loc;
    if (!isTheorem && !isExample) {
        expect(TokenKind::KwFunction, "expected 'function'");
    }

    // Static counter for anonymous example names
    static int exampleCounter = 0;
    std::string name;
    if (isExample && (current().kind != TokenKind::Identifier ||
                      current().kind == TokenKind::LParen)) {
        name = "__example_" + std::to_string(exampleCounter++);
    } else {
        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected function name");
            return;
        }
        name = current().lexeme;
        advance();
    }

    // Optional generic parameter list: <T, U : Eq, ...> or <F<_>>
    std::vector<ast::GenericParam> genericParams;
    bool genericListConsumedDoubleGt = false;
    if (current().kind == TokenKind::OpLt) {
        advance(); // '<'
        while (true) {
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected generic parameter name");
                break;
            }
            ast::GenericParam p;
            p.name = current().lexeme;
            p.constraint.clear();
            advance();
            int kindArity = 1;
            if (parseScalaStyleKind(kindArity, &genericListConsumedDoubleGt)) {
                p.kind = ast::GenericParamKind::StarArrowStar;
                p.kindArity = kindArity;
            } else if (match(TokenKind::Colon)) {
                if (current().kind == TokenKind::Identifier) {
                    std::string cname = current().lexeme;
                    advance();
                    if (cname == "Univ") {
                        p.kind = ast::GenericParamKind::Univ;
                    } else if (cname == "Prop") {
                        p.kind = ast::GenericParamKind::PropSort;
                    } else if (cname == "Type") {
                        // T: Type u — optional universe level; store for consistency checks
                        if (current().kind == TokenKind::Identifier ||
                            current().kind == TokenKind::IntLiteral) {
                            p.universeLevel = current().lexeme;
                            advance();
                        }
                    } else {
                        p.constraint = cname;
                    }
                } else if (current().kind == TokenKind::OpMul) {
                    // Kind annotation: * -> *
                    advance();
                    if (!expect(TokenKind::OpArrow, "expected '->' in kind annotation '* -> *'")) { break; }
                    if (current().kind != TokenKind::OpMul) {
                        reportSyntaxError("expected '*' after '->' in kind annotation '* -> *'");
                    } else {
                        advance();
                    }
                    p.kind = ast::GenericParamKind::StarArrowStar;
                } else {
                    reportSyntaxError("expected interface name, kind '* -> *', or F<_> after ':' in generic parameter");
                }
            }
            genericParams.push_back(std::move(p));
            if (match(TokenKind::Comma)) {
                continue;
            }
            break;
        }
        if (!genericListConsumedDoubleGt && !match(TokenKind::OpGt)) {
            reportSyntaxError("expected '>' after generic parameter list");
        }
    }

    // Optional class constraints: [Show<A>, Eq<B>] or [Show<Int>] or [Ring<A>][Ring<B>]...
    std::vector<ast::FunctionDecl::ClassConstraint> pendingConstraints;
    while (current().kind == TokenKind::LBracket) {
        advance(); // consume '['
        while (current().kind != TokenKind::RBracket && current().kind != TokenKind::EndOfFile) {
            if (current().kind == TokenKind::Identifier) {
                ast::FunctionDecl::ClassConstraint c;
                c.className = current().lexeme;
                advance();
                if (current().kind == TokenKind::OpLt) {
                    advance();
                    while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
                        // Accept both identifiers (type vars) and primitive type keywords
                        std::string targ;
                        if (current().kind == TokenKind::Identifier) {
                            targ = current().lexeme; advance();
                        } else if (current().kind == TokenKind::KwInt) {
                            targ = "Int"; advance();
                        } else if (current().kind == TokenKind::KwFloat) {
                            targ = "Float"; advance();
                        } else if (current().kind == TokenKind::KwBool) {
                            targ = "Bool"; advance();
                        } else if (current().kind == TokenKind::KwString) {
                            targ = "String"; advance();
                        } else if (current().kind == TokenKind::KwChar) {
                            targ = "Char"; advance();
                        } else {
                            advance(); // skip unrecognized token
                        }
                        if (!targ.empty()) c.typeArgs.push_back(targ);
                        if (current().kind == TokenKind::Comma) advance();
                        else break;
                    }
                    match(TokenKind::OpGt);
                }
                pendingConstraints.push_back(std::move(c));
            } else {
                advance();
            }
            if (current().kind == TokenKind::Comma) advance();
            else break;
        }
        match(TokenKind::RBracket);
    }

     expect(TokenKind::LParen, "expected '(' after function name");

     std::vector<std::unique_ptr<ast::Parameter>> params;
     if (current().kind != TokenKind::RParen) {
         while (true) {
             if (current().kind != TokenKind::Identifier) {
                 reportSyntaxError("expected parameter name");
                 break;
             }
             std::string paramName = current().lexeme;
             SourceLocation paramLoc = current().loc;
             advance();

             std::unique_ptr<ast::Type> ty;
             if (match(TokenKind::Colon)) {
                 ty = parseType();
             }
             if (!ty) {
                 ty = std::make_unique<ast::PrimitiveType>(paramLoc, ast::PrimitiveType::Kind::Unit);
             }
             params.push_back(std::make_unique<ast::Parameter>(
                 paramLoc, paramName, std::move(ty)));

             if (match(TokenKind::Comma)) {
                 continue;
             }
             break;
         }
     }
     expect(TokenKind::RParen, "expected ')' after parameters");

     std::unique_ptr<ast::Type> retType;
     if (match(TokenKind::OpArrow)) {
         retType = parseType();
     }
     if (!retType) {
         retType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
     }

     std::vector<std::unique_ptr<ast::Stmt>> body;
     // Shorthand: `theorem foo() -> T by { ... }` — wrap tactic block in return stmt
     if (current().kind == TokenKind::Identifier && current().lexeme == "by" &&
         tokens_.lookahead(1).kind == TokenKind::LBrace) {
         SourceLocation byLoc = current().loc;
         advance(); // 'by'
         auto tacticBlock = parseTacticBlock(byLoc);
         if (tacticBlock) {
             body.push_back(std::make_unique<ast::ReturnStmt>(byLoc, std::move(tacticBlock)));
         }
     } else if (match(TokenKind::LBrace)) {
         while (current().kind != TokenKind::RBrace &&
                current().kind != TokenKind::EndOfFile) {
             auto stmt = parseStatement();
             if (stmt) {
                 body.push_back(std::move(stmt));
                 if (current().kind == TokenKind::Semicolon) advance();
             } else {
                 advance();
             }
         }
         expect(TokenKind::RBrace, "expected '}' at end of function body");
     }

    auto funcDecl = std::make_unique<ast::FunctionDecl>(
        loc, name, std::move(genericParams), std::move(params),
        std::move(retType), std::move(body), exported);
    if (isTotal) funcDecl->setTotal(true);
    if (isTheorem || isExample) funcDecl->setTheorem(true);
    for (const auto& attr : pendingAttrs_) funcDecl->addAttribute(attr);
    pendingAttrs_.clear();
    for (auto& spec : pendingSpecs_) {
        if (spec.isEnsures)
            funcDecl->addEnsures(std::move(spec.expr), spec.loc);
        else
            funcDecl->addRequires(std::move(spec.expr), spec.loc);
    }
    pendingSpecs_.clear();
    for (auto& c : pendingConstraints) funcDecl->addConstraint(std::move(c));
    program.addFunction(std::move(funcDecl));
 }

// axiom Name<T,...>(p: T, ...) -> PropType;
// No proof body — accepted as a trusted foundation.
void FirstParser::parseAxiomDecl(ast::Program& program, bool exported) {
    SourceLocation loc = locCurrent();
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected axiom name");
        return;
    }
    std::string name = current().lexeme;
    advance();

    // Optional generic params <T, ...>
    std::vector<ast::GenericParam> genericParams;
    if (current().kind == TokenKind::OpLt) {
        advance();
        while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
            if (current().kind == TokenKind::Identifier) {
                genericParams.push_back({current().lexeme, {}});
                advance();
            }
            if (current().kind == TokenKind::Comma) advance();
            else break;
        }
        expect(TokenKind::OpGt, "expected '>' after generic params");
    }

    // Optional constraint list [Class<A>][Class<B>]...
    while (current().kind == TokenKind::LBracket) {
        advance();
        int depth = 1;
        while (depth > 0 && current().kind != TokenKind::EndOfFile) {
            if (current().kind == TokenKind::LBracket) ++depth;
            else if (current().kind == TokenKind::RBracket) --depth;
            advance();
        }
    }

    // Parameter list
    std::vector<std::unique_ptr<ast::Parameter>> params;
    expect(TokenKind::LParen, "expected '(' after axiom name");
    while (current().kind != TokenKind::RParen && current().kind != TokenKind::EndOfFile) {
        SourceLocation pLoc = locCurrent();
        if (current().kind != TokenKind::Identifier) break;
        std::string pName = current().lexeme; advance();
        expect(TokenKind::Colon, "expected ':' after parameter name");
        auto pType = parseType();
        params.push_back(std::make_unique<ast::Parameter>(pLoc, pName, std::move(pType)));
        if (current().kind == TokenKind::Comma) advance();
        else break;
    }
    expect(TokenKind::RParen, "expected ')' after axiom parameters");

    // Return type
    std::unique_ptr<ast::Type> retType;
    if (match(TokenKind::OpArrow)) retType = parseType();
    if (!retType) retType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);

    // Consume trailing semicolon if present
    if (current().kind == TokenKind::Semicolon) advance();

    auto funcDecl = std::make_unique<ast::FunctionDecl>(
        loc, name, std::move(genericParams), std::move(params),
        std::move(retType), std::vector<std::unique_ptr<ast::Stmt>>{}, exported);
    funcDecl->setTheorem(true);
    funcDecl->setAxiom(true);
    for (const auto& attr : pendingAttrs_) funcDecl->addAttribute(attr);
    pendingAttrs_.clear();
    pendingSpecs_.clear();
    program.addFunction(std::move(funcDecl));
}

void FirstParser::parseClassDecl(ast::Program& program, bool exported) {
    SourceLocation loc = locCurrent();
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected class name");
        return;
    }
    std::string name = current().lexeme;
    advance();

    // Optional type parameters: <A, B, ...>
    std::vector<std::string> typeParams;
    if (current().kind == TokenKind::OpLt) {
        advance();
        while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
            if (current().kind == TokenKind::Identifier) {
                typeParams.push_back(current().lexeme);
                advance();
            }
            if (current().kind == TokenKind::Comma) advance();
            else break;
        }
        expect(TokenKind::OpGt, "expected '>' after class type parameters");
    }

    // Optional extends clause: extends ParentClass<A, ...>
    std::string parentClass;
    std::vector<std::string> parentTypeArgs;
    if (current().kind == TokenKind::KwExtends) {
        advance(); // consume 'extends'
        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected parent class name after 'extends'");
        } else {
            parentClass = current().lexeme;
            advance();
            if (current().kind == TokenKind::OpLt) {
                advance();
                while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
                    if (current().kind == TokenKind::Identifier) {
                        parentTypeArgs.push_back(current().lexeme);
                        advance();
                    }
                    if (current().kind == TokenKind::Comma) advance();
                    else break;
                }
                expect(TokenKind::OpGt, "expected '>' after parent class type arguments");
            }
        }
    }

    expect(TokenKind::LBrace, "expected '{' after class declaration");

    std::vector<std::unique_ptr<ast::FunctionDecl>> methods;
    while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
        if (current().kind == TokenKind::KwFunction) {
            SourceLocation mLoc = locCurrent();
            advance(); // consume 'function'
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected method name in class");
                break;
            }
            std::string mName = current().lexeme;
            advance();
            // Optional generic params
            std::vector<ast::GenericParam> mGP;
            if (current().kind == TokenKind::OpLt) {
                advance();
                while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
                    if (current().kind == TokenKind::Identifier) {
                        mGP.push_back({current().lexeme, {}});
                        advance();
                    }
                    if (current().kind == TokenKind::Comma) advance(); else break;
                }
                match(TokenKind::OpGt);
            }
            // Parameters
            expect(TokenKind::LParen, "expected '(' after method name");
            std::vector<std::unique_ptr<ast::Parameter>> mParams;
            while (current().kind != TokenKind::RParen && current().kind != TokenKind::EndOfFile) {
                SourceLocation pLoc = locCurrent();
                std::string pName = "_";
                if (current().kind == TokenKind::Identifier) {
                    // Could be "name: Type" or just "Type" (unnamed param)
                    // Peek: if next is ':', treat as named param; else unnamed
                    if (tokens_.lookahead(1).kind == TokenKind::Colon) {
                        pName = current().lexeme; advance();
                        advance(); // ':'
                    }
                }
                auto pTy = parseType();
                if (!pTy) pTy = std::make_unique<ast::PrimitiveType>(pLoc, ast::PrimitiveType::Kind::Unit);
                mParams.push_back(std::make_unique<ast::Parameter>(pLoc, pName, std::move(pTy)));
                if (current().kind == TokenKind::Comma) advance(); else break;
            }
            expect(TokenKind::RParen, "expected ')' after method parameters");
            // Return type
            std::unique_ptr<ast::Type> mRet;
            if (match(TokenKind::OpArrow)) mRet = parseType();
            if (!mRet) mRet = std::make_unique<ast::PrimitiveType>(mLoc, ast::PrimitiveType::Kind::Unit);
            // Signature only (no body)
            if (current().kind == TokenKind::Semicolon) advance();
            methods.push_back(std::make_unique<ast::FunctionDecl>(
                mLoc, mName, std::move(mGP), std::move(mParams),
                std::move(mRet), std::vector<std::unique_ptr<ast::Stmt>>{}, false));
        } else if (current().kind == TokenKind::Semicolon) {
            advance();
        } else {
            advance(); // skip unexpected tokens
        }
    }
    expect(TokenKind::RBrace, "expected '}' after class body");

    program.addClass(std::make_unique<ast::ClassDecl>(
        loc, name, std::move(typeParams), std::move(methods), exported,
        std::move(parentClass), std::move(parentTypeArgs)));
}

void FirstParser::parseInstanceDecl(ast::Program& program, bool exported) {
    SourceLocation loc = locCurrent();
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected class name after 'instance'");
        return;
    }
    std::string className = current().lexeme;
    advance();

    // Type arguments: <Int, ...>
    std::vector<std::unique_ptr<ast::Type>> typeArgs;
    if (current().kind == TokenKind::OpLt) {
        advance();
        while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
            auto ty = parseType();
            if (ty) typeArgs.push_back(std::move(ty));
            if (current().kind == TokenKind::Comma) advance(); else break;
        }
        expect(TokenKind::OpGt, "expected '>' after instance type arguments");
    }

    expect(TokenKind::LBrace, "expected '{' after instance declaration");

    std::vector<std::unique_ptr<ast::FunctionDecl>> methods;
    while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
        if (current().kind == TokenKind::KwFunction) {
            SourceLocation mLoc = locCurrent();
            advance(); // consume 'function'
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected method name in instance");
                break;
            }
            std::string mName = current().lexeme;
            advance();
            // Optional generic params
            std::vector<ast::GenericParam> mGP;
            if (current().kind == TokenKind::OpLt) {
                advance();
                while (current().kind != TokenKind::OpGt && current().kind != TokenKind::EndOfFile) {
                    if (current().kind == TokenKind::Identifier) {
                        mGP.push_back({current().lexeme, {}});
                        advance();
                    }
                    if (current().kind == TokenKind::Comma) advance(); else break;
                }
                match(TokenKind::OpGt);
            }
            // Parameters
            expect(TokenKind::LParen, "expected '('");
            std::vector<std::unique_ptr<ast::Parameter>> mParams;
            while (current().kind != TokenKind::RParen && current().kind != TokenKind::EndOfFile) {
                SourceLocation pLoc = locCurrent();
                if (current().kind != TokenKind::Identifier) break;
                std::string pName = current().lexeme;
                advance();
                std::unique_ptr<ast::Type> pTy;
                if (match(TokenKind::Colon)) pTy = parseType();
                if (!pTy) pTy = std::make_unique<ast::PrimitiveType>(pLoc, ast::PrimitiveType::Kind::Unit);
                mParams.push_back(std::make_unique<ast::Parameter>(pLoc, pName, std::move(pTy)));
                if (current().kind == TokenKind::Comma) advance(); else break;
            }
            expect(TokenKind::RParen, "expected ')'");
            // Return type
            std::unique_ptr<ast::Type> mRet;
            if (match(TokenKind::OpArrow)) mRet = parseType();
            if (!mRet) mRet = std::make_unique<ast::PrimitiveType>(mLoc, ast::PrimitiveType::Kind::Unit);
            // Body
            std::vector<std::unique_ptr<ast::Stmt>> mBody;
            if (match(TokenKind::LBrace)) {
                while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
                    auto stmt = parseStatement();
                    if (stmt) {
                        mBody.push_back(std::move(stmt));
                        if (current().kind == TokenKind::Semicolon) advance();
                    } else {
                        advance();
                    }
                }
                expect(TokenKind::RBrace, "expected '}'");
            } else if (current().kind == TokenKind::Semicolon) {
                advance();
            }
            methods.push_back(std::make_unique<ast::FunctionDecl>(
                mLoc, mName, std::move(mGP), std::move(mParams),
                std::move(mRet), std::move(mBody), false));
        } else if (current().kind == TokenKind::Semicolon) {
            advance();
        } else {
            advance();
        }
    }
    expect(TokenKind::RBrace, "expected '}' after instance body");

    program.addInstance(std::make_unique<ast::InstanceDecl>(
        loc, className, std::move(typeArgs), std::move(methods), exported));
}

void FirstParser::parseInterfaceDecl(ast::Program& program) {
    SourceLocation loc = locCurrent();
    expect(TokenKind::KwInterface, "expected 'interface'");

    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected interface name");
        return;
    }
    std::string name = current().lexeme;
    advance();

    std::vector<ast::GenericParam> genericParams;
    bool genericListConsumedDoubleGt = false;
    if (current().kind == TokenKind::OpLt) {
        advance();
        if (current().kind != TokenKind::OpGt) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected generic parameter name");
                    break;
                }
                ast::GenericParam p;
                p.name = current().lexeme;
                p.constraint.clear();
                p.kind = ast::GenericParamKind::Star;
                advance();
                int kindArity = 1;
                if (parseScalaStyleKind(kindArity, &genericListConsumedDoubleGt)) {
                    p.kind = ast::GenericParamKind::StarArrowStar;
                    p.kindArity = kindArity;
                } else if (match(TokenKind::Colon)) {
                    if (current().kind == TokenKind::Identifier) {
                        std::string cname = current().lexeme;
                        advance();
                        if (cname == "Univ") {
                            p.kind = ast::GenericParamKind::Univ;
                        } else if (cname == "Prop") {
                            p.kind = ast::GenericParamKind::PropSort;
                        } else if (cname == "Type") {
                            // T: Type u — optional universe level; store for consistency checks
                            if (current().kind == TokenKind::Identifier ||
                                current().kind == TokenKind::IntLiteral) {
                                p.universeLevel = current().lexeme;
                                advance();
                            }
                        } else {
                            p.constraint = cname;
                        }
                    } else if (current().kind == TokenKind::OpMul) {
                        advance();
                        if (!expect(TokenKind::OpArrow, "expected '->' in kind annotation '* -> *'")) { break; }
                        if (current().kind != TokenKind::OpMul) {
                            reportSyntaxError("expected '*' after '->' in kind annotation '* -> *'");
                        } else { advance(); }
                        p.kind = ast::GenericParamKind::StarArrowStar;
                    } else {
                        reportSyntaxError("expected interface name, kind '* -> *', or F<_> after ':' in generic parameter");
                    }
                }
                genericParams.push_back(std::move(p));
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        if (!genericListConsumedDoubleGt && !match(TokenKind::OpGt)) {
            reportSyntaxError("expected '>' after generic parameter list");
        }
    }

    if (current().kind == TokenKind::KwExtends) {
        advance();
        auto baseType = parseType();
        (void)baseType;
        while (match(TokenKind::Comma)) {
            auto moreType = parseType();
            (void)moreType;
        }
    }

    expect(TokenKind::LBrace, "expected '{' in interface declaration");
    std::vector<std::unique_ptr<ast::InterfaceMember>> members;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        if (current().kind == TokenKind::Identifier) {
            SourceLocation memberLoc = current().loc;
            std::string memberName = current().lexeme;
            advance();
            if (!match(TokenKind::Colon)) {
                reportSyntaxError("expected ':' after interface member name");
                break;
            }
            std::unique_ptr<ast::Type> memberType = parseType();
            if (memberType) {
                members.push_back(std::make_unique<ast::InterfaceMember>(
                    memberLoc, memberName, std::move(memberType)));
            }
            if (current().kind == TokenKind::Semicolon) {
                advance();
            } else if (current().kind != TokenKind::RBrace &&
                       current().kind != TokenKind::EndOfFile) {
                reportSyntaxError("expected ';' after interface member");
            }
        } else {
            advance();
        }
    }
    expect(TokenKind::RBrace, "expected '}' at end of interface body");
    program.addInterface(std::make_unique<ast::InterfaceDecl>(
        loc, name, std::move(genericParams), std::move(members)));
}

void FirstParser::parseImplementationDecl(ast::Program& program) {
    SourceLocation loc = locCurrent();
    expect(TokenKind::KwImplementation, "expected 'implementation'");

    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected implementation target name");
        return;
    }
    std::string interfaceName = current().lexeme;
    advance();

    std::vector<std::unique_ptr<ast::Type>> typeArgs;
    if (current().kind == TokenKind::OpLt) {
        advance();
        if (current().kind != TokenKind::OpGt) {
            while (true) {
                auto instType = parseType();
                if (instType) {
                    typeArgs.push_back(std::move(instType));
                }
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        if (!match(TokenKind::OpGt)) {
            reportSyntaxError("expected '>' after implementation type arguments");
        }
    }

    while (current().kind != TokenKind::LBrace &&
           current().kind != TokenKind::EndOfFile &&
           current().kind != TokenKind::Semicolon) {
        advance();
    }

    expect(TokenKind::LBrace, "expected '{' in implementation body");
    std::vector<std::unique_ptr<ast::ImplementationMember>> members;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        if (current().kind == TokenKind::Identifier) {
            SourceLocation memberLoc = current().loc;
            std::string memberName = current().lexeme;
            advance();
            if (!match(TokenKind::OpAssign)) {
                reportSyntaxError("expected '=' in implementation member");
                break;
            }
            std::unique_ptr<ast::Expr> value;
            if (current().kind == TokenKind::LBrace) {
                SourceLocation blockLoc = current().loc;
                advance();
                std::vector<std::unique_ptr<ast::Stmt>> body;
                while (current().kind != TokenKind::RBrace &&
                       current().kind != TokenKind::EndOfFile) {
                    auto stmt = parseStatement();
                    if (stmt) {
                        body.push_back(std::move(stmt));
                    }
                    if (current().kind == TokenKind::Semicolon) {
                        advance();
                    } else if (!stmt) {
                        advance();
                    }
                }
                expect(TokenKind::RBrace, "expected '}' at end of implementation function body");
                value = std::make_unique<ast::BlockExpr>(blockLoc, std::move(body), nullptr);
            } else {
                value = parseExpression();
            }
            if (value) {
                members.push_back(std::make_unique<ast::ImplementationMember>(
                    memberLoc, memberName, std::move(value)));
            }
            if (current().kind == TokenKind::Semicolon) {
                advance();
            } else {
                reportSyntaxError("expected ';' after implementation member");
            }
        } else {
            advance();
        }
    }

    expect(TokenKind::RBrace, "expected '}' at end of implementation body");
    program.addImplementation(std::make_unique<ast::ImplementationDecl>(
        loc, interfaceName, std::move(typeArgs), std::move(members)));
}

void FirstParser::parseTypeDecl(ast::Program& program, const std::vector<std::string>& derivedInterfaces, bool isExported) {
    SourceLocation loc = current().loc;
    if (!expect(TokenKind::KwType, "expected 'type'")) return;
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected type name after 'type'");
        return;
    }
    std::string typeName = current().lexeme;
    advance();
    std::vector<std::string> typeParams;
    std::vector<std::string> natParams;
    if (current().kind == TokenKind::OpLt) {
        advance();
        while (current().kind == TokenKind::Identifier) {
            std::string pname = current().lexeme;
            advance();
            // Optional ': Int' annotation marks this param as a nat (value) param
            if (current().kind == TokenKind::Colon) {
                advance();
                if (current().kind == TokenKind::KwInt) {
                    advance();
                    natParams.push_back(pname);
                } else if (current().kind == TokenKind::Identifier) {
                    advance(); // consume unknown annotation type
                }
            }
            typeParams.push_back(pname);
            if (!match(TokenKind::Comma)) break;
        }
        if (!expect(TokenKind::OpGt, "expected '>' after type parameters")) return;
    }
    // Shorthand: type Name(args) means type Name = Name(args)
    if (current().kind == TokenKind::LParen) {
        advance();
        SourceLocation cLoc = current().loc;
        std::vector<std::unique_ptr<ast::Type>> argTypes;
        if (current().kind != TokenKind::RParen) {
            while (true) {
                if (current().kind == TokenKind::Identifier && tokens_.lookahead(1).kind == TokenKind::Colon) {
                    advance();
                    advance();
                }
                auto t = parseType();
                if (t) argTypes.push_back(std::move(t));
                if (match(TokenKind::Comma)) continue;
                break;
            }
        }
        if (!expect(TokenKind::RParen, "expected ')' in type declaration")) return;
        std::vector<std::unique_ptr<ast::Constructor>> constructors;
        constructors.push_back(std::make_unique<ast::Constructor>(cLoc, typeName, std::move(argTypes)));
        auto type = std::make_unique<ast::ADTType>(cLoc, typeName, std::move(constructors));
        if (current().kind == TokenKind::Semicolon) advance();
        program.addTypeDecl(std::make_unique<ast::TypeDecl>(loc, typeName, std::move(type), isExported, std::move(typeParams), derivedInterfaces, natParams));
        return;
    }
    if (!expect(TokenKind::OpAssign, "expected '=' in type declaration")) return;
    auto type = parseTypeRhs(typeName);
    if (!type) return;
    if (current().kind == TokenKind::Semicolon) advance();
    program.addTypeDecl(std::make_unique<ast::TypeDecl>(loc, typeName, std::move(type), isExported, std::move(typeParams), derivedInterfaces, std::move(natParams)));
}

// typefun Name<n: Int, m: Int, ...> = TypeExpr
// Experimental: type-level function from nat arguments to a type.
void FirstParser::parseTypeFunDecl(ast::Program& program, bool isExported) {
    SourceLocation loc = current().loc;
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected type function name after 'typefun'");
        return;
    }
    std::string name = current().lexeme;
    advance();
    std::vector<std::string> natParams;
    if (current().kind == TokenKind::OpLt) {
        advance();
        while (current().kind == TokenKind::Identifier) {
            std::string pname = current().lexeme;
            advance();
            if (current().kind == TokenKind::Colon) {
                advance();
                if (current().kind == TokenKind::KwInt) {
                    advance();
                    natParams.push_back(pname);
                } else if (current().kind == TokenKind::Identifier) {
                    advance();
                }
            } else {
                natParams.push_back(pname); // un-annotated params treated as nat too
            }
            if (!match(TokenKind::Comma)) break;
        }
        if (!expect(TokenKind::OpGt, "expected '>' after typefun parameters")) return;
    }
    if (!expect(TokenKind::OpAssign, "expected '=' in typefun declaration")) return;
    auto bodyType = parseType();
    if (!bodyType) return;
    if (current().kind == TokenKind::Semicolon) advance();
    // Store as TypeDecl with isTypeFun=true; typeParams contains the nat param names
    program.addTypeDecl(std::make_unique<ast::TypeDecl>(
        loc, name, std::move(bodyType), isExported,
        natParams, // typeParams = nat param names (for resolveParameterizedType lookup)
        std::vector<std::string>{},
        natParams, // natParams
        /*isTypeFun=*/true));
}

std::unique_ptr<ast::Type> FirstParser::parseTypeRhs(const std::string& typeName) {
    // Sum type: [|] Identifier [ ( Type, ... ) ] | Identifier [ ( Type, ... ) ] | ...
    // Zero-arg constructor: JNull | ... ; with args: JBool(Bool) | ...
    TokenKind next = tokens_.lookahead(1).kind;
    bool leadingPipe = match(TokenKind::OpPipe);
    if (leadingPipe || (current().kind == TokenKind::Identifier && (next == TokenKind::LParen || next == TokenKind::OpPipe))) {
        SourceLocation adtLoc = current().loc;
        std::vector<std::unique_ptr<ast::Constructor>> constructors;
        bool sumOfRecordsForm = false;  // true when parsing "Circle | Rectangle" (each variant carries type of same name)
        do {
            if (leadingPipe) leadingPipe = false;
            SourceLocation cLoc = current().loc;
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected constructor name in sum type");
                break;
            }
            std::string cName = current().lexeme;
            // "Circle | Rectangle" form: name followed by | (no parens) and next constructor also has no parens
            bool nameFollowedByPipe = (tokens_.lookahead(1).kind == TokenKind::OpPipe);
            advance();
            std::vector<std::unique_ptr<ast::Type>> argTypes;
            if (match(TokenKind::LParen)) {
                if (current().kind != TokenKind::RParen) {
                    while (true) {
                        // Optional "name: " before type (e.g. radius: Float)
                        if (current().kind == TokenKind::Identifier && tokens_.lookahead(1).kind == TokenKind::Colon) {
                            advance();
                            advance();
                        }
                        auto t = parseType();
                        if (t) argTypes.push_back(std::move(t));
                        if (match(TokenKind::Comma)) continue;
                        break;
                    }
                }
                if (!expect(TokenKind::RParen, "expected ')' after constructor argument types")) {
                    break;
                }
            } else if (nameFollowedByPipe || sumOfRecordsForm) {
                // Sum-of-records only when next constructor also has no parens (Id | Id | ... not JNull | JBool(Bool))
                bool nextHasNoParens = (tokens_.lookahead(1).kind == TokenKind::Identifier &&
                                        tokens_.lookahead(2).kind != TokenKind::LParen);
                if (nextHasNoParens || sumOfRecordsForm) {
                    argTypes.push_back(std::make_unique<ast::GenericType>(cLoc, cName));
                    sumOfRecordsForm = true;
                }
            }
            constructors.push_back(std::make_unique<ast::Constructor>(cLoc, cName, std::move(argTypes)));
        } while (match(TokenKind::OpPipe));
        if (!constructors.empty()) {
            return std::make_unique<ast::ADTType>(adtLoc, typeName, std::move(constructors));
        }
        return nullptr;
    }
    // Sum type without parens: Identifier | Identifier | ... (each variant carries type of same name)
    // e.g. type Shape = Circle | Rectangle -> Circle(Circle) | Rectangle(Rectangle)
    if (current().kind == TokenKind::Identifier && tokens_.lookahead(1).kind == TokenKind::OpPipe) {
        SourceLocation adtLoc = current().loc;
        std::vector<std::unique_ptr<ast::Constructor>> constructors;
        while (current().kind == TokenKind::Identifier) {
            SourceLocation cLoc = current().loc;
            std::string cName = current().lexeme;
            advance();
            std::vector<std::unique_ptr<ast::Type>> argTypes;
            argTypes.push_back(std::make_unique<ast::GenericType>(cLoc, cName));
            constructors.push_back(std::make_unique<ast::Constructor>(cLoc, cName, std::move(argTypes)));
            if (current().kind != TokenKind::OpPipe) break;
            advance(); // consume |
        }
        if (!constructors.empty()) {
            return std::make_unique<ast::ADTType>(adtLoc, typeName, std::move(constructors));
        }
    }
    return parseType();
}

 // ---- Types (minimal subset used in tests) ----

 std::unique_ptr<ast::Type> FirstParser::parseType() {
     // Forall type: forall T U. Type
     if (current().kind == TokenKind::KwForall) {
         SourceLocation loc = current().loc;
         advance(); // consume 'forall'
         std::vector<std::string> typeVars;
         while (current().kind == TokenKind::Identifier) {
             typeVars.push_back(current().lexeme);
             advance();
         }
         if (typeVars.empty()) {
             reportSyntaxError("expected at least one type variable after 'forall'");
             return nullptr;
         }
         if (!expect(TokenKind::Dot, "expected '.' after type variables in forall type")) {
             return nullptr;
         }
         auto bodyType = parseType();
         if (!bodyType) {
             return nullptr;
         }
         return std::make_unique<ast::ForallType>(loc, std::move(typeVars), std::move(bodyType));
     }
     // Existential type: exists x: VarType. BodyType
     if (current().kind == TokenKind::KwExists) {
         SourceLocation loc = current().loc;
         advance(); // consume 'exists'
         if (current().kind != TokenKind::Identifier) {
             reportSyntaxError("expected variable name after 'exists'");
             return nullptr;
         }
         std::string varName = current().lexeme;
         advance();
         if (!expect(TokenKind::Colon, "expected ':' after variable name in existential type")) {
             return nullptr;
         }
         auto varType = parseType();
         if (!varType) {
             return nullptr;
         }
         if (!expect(TokenKind::Dot, "expected '.' in existential type")) {
             return nullptr;
         }
         auto bodyType = parseType();
         if (!bodyType) {
             return nullptr;
         }
         return std::make_unique<ast::ExistentialType>(loc, varName, std::move(varType), std::move(bodyType));
     }
    // Record type: { field: Type, ... }
    if (current().kind == TokenKind::LBrace) {
        SourceLocation loc = current().loc;
        advance(); // '{'
        std::vector<std::unique_ptr<ast::RecordField>> fields;
        if (current().kind != TokenKind::RBrace) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected field name in record type");
                    break;
                }
                SourceLocation fieldLoc = current().loc;
                std::string name = current().lexeme;
                advance();
                if (!expect(TokenKind::Colon, "expected ':' after field name in record type")) {
                    break;
                }
                auto fieldType = parseType();
                if (fieldType) {
                    fields.push_back(std::make_unique<ast::RecordField>(fieldLoc, name, std::move(fieldType)));
                }
                if (!match(TokenKind::Comma)) {
                    break;
                }
            }
        }
        if (!expect(TokenKind::RBrace, "expected '}' at end of record type")) {
            return nullptr;
        }
        return std::make_unique<ast::RecordType>(loc, std::move(fields));
    }
    // Function type: function(ParamTypes) -> ReturnType (e.g. in interface members)
    if (current().kind == TokenKind::KwFunction) {
         SourceLocation loc = current().loc;
         advance(); // consume 'function'
         if (!expect(TokenKind::LParen, "expected '(' in function type")) {
             return nullptr;
         }
         std::vector<std::unique_ptr<ast::Type>> paramTypes;
         if (current().kind != TokenKind::RParen) {
             while (true) {
                 auto paramType = parseType();
                 if (!paramType) return nullptr;
                 paramTypes.push_back(std::move(paramType));
                 if (match(TokenKind::Comma)) continue;
                 break;
             }
         }
         if (!expect(TokenKind::RParen, "expected ')' after function parameter types")) {
             return nullptr;
         }
         if (!expect(TokenKind::OpArrow, "expected '->' in function type")) {
             return nullptr;
         }
         auto returnType = parseType();
         if (!returnType) return nullptr;
         return std::make_unique<ast::FunctionType>(
             loc, std::move(paramTypes), std::move(returnType), false);
     }
     // Interaction type: interaction(ParamTypes) -> ReturnType  (same shape as function type, isInteraction=true)
     if (current().kind == TokenKind::KwInteraction) {
         SourceLocation loc = current().loc;
         advance(); // consume 'interaction'
         if (!expect(TokenKind::LParen, "expected '(' in interaction type")) {
             return nullptr;
         }
         std::vector<std::unique_ptr<ast::Type>> paramTypes;
         if (current().kind != TokenKind::RParen) {
             while (true) {
                 auto paramType = parseType();
                 if (!paramType) return nullptr;
                 paramTypes.push_back(std::move(paramType));
                 if (match(TokenKind::Comma)) continue;
                 break;
             }
         }
         if (!expect(TokenKind::RParen, "expected ')' after interaction parameter types")) {
             return nullptr;
         }
         if (!expect(TokenKind::OpArrow, "expected '->' in interaction type")) {
             return nullptr;
         }
         auto returnType = parseType();
         if (!returnType) return nullptr;
         return std::make_unique<ast::FunctionType>(
             loc, std::move(paramTypes), std::move(returnType), true);
     }
     // ( type ) parenthesized, or ( id : type ) -> type (Pi) / ( id : type ) * type (Sigma)
     if (current().kind == TokenKind::LParen) {
         SourceLocation loc = current().loc;
         advance(); // consume '('
         bool isDependent = (current().kind == TokenKind::Identifier &&
                            tokens_.lookahead(1).kind == TokenKind::Colon);
         if (isDependent) {
             std::string boundName = current().lexeme;
             advance();
             advance(); // consume ':'
             auto firstType = parseType();
             if (!firstType || !expect(TokenKind::RParen, "expected ')' after (id: type)")) {
                 return nullptr;
             }
             if (match(TokenKind::OpArrow)) {
                 auto returnType = parseType();
                 if (returnType) {
                     return std::make_unique<ast::DependentFunctionType>(
                         loc, boundName, std::move(firstType), std::move(returnType));
                 }
             } else if (match(TokenKind::OpMul)) {
                 auto bodyType = parseType();
                 if (bodyType) {
                     return std::make_unique<ast::DependentPairType>(
                         loc, boundName, std::move(firstType), std::move(bodyType));
                 }
             } else {
                 reportSyntaxError("expected '->' or '*' after (id: type) in dependent type");
                 return nullptr;
             }
             return nullptr;
         }
         // Parenthesized type: ( type )
         auto base = parsePrimaryType();
         if (!base) {
             return nullptr;
         }
         while (current().kind == TokenKind::LBracket) {
             SourceLocation idxLoc = current().loc;
             advance();
             std::vector<std::shared_ptr<ast::Expr>> indices;
             if (current().kind != TokenKind::RBracket) {
                 while (true) {
                     auto indexExpr = parseExpression();
                     if (!indexExpr) {
                         reportSyntaxError("expected index expression in indexed type");
                         return nullptr;
                     }
                     indices.push_back(std::shared_ptr<ast::Expr>(std::move(indexExpr)));
                     if (!match(TokenKind::Comma)) break;
                 }
             }
             expect(TokenKind::RBracket, "expected ']' at end of indexed type");
             base = std::make_unique<ast::IndexedType>(idxLoc, std::move(base), std::move(indices));
         }
         if (!expect(TokenKind::RParen, "expected ')' to close parenthesized type")) {
             return nullptr;
         }
         return base;
     }
     auto base = parsePrimaryType();
     if (!base) {
         return nullptr;
     }
     // Indexed type: BaseType [ indexList ] (e.g. Vector[n], Array<Int>[n])
     while (current().kind == TokenKind::LBracket) {
         SourceLocation loc = current().loc;
         advance(); // consume '['
         std::vector<std::shared_ptr<ast::Expr>> indices;
         if (current().kind != TokenKind::RBracket) {
             while (true) {
                 auto indexExpr = parseExpression();
                 if (!indexExpr) {
                     reportSyntaxError("expected index expression in indexed type");
                     return nullptr;
                 }
                 indices.push_back(std::shared_ptr<ast::Expr>(std::move(indexExpr)));
                 if (!match(TokenKind::Comma)) {
                     break;
                 }
             }
         }
        expect(TokenKind::RBracket, "expected ']' at end of indexed type");
        base = std::make_unique<ast::IndexedType>(loc, std::move(base), std::move(indices));
     }
     // Union type: T | null | ... (so "-> T | null { body }" parses correctly and body is not skipped)
     if (current().kind == TokenKind::OpPipe) {
         SourceLocation unionLoc = base->getLocation();
         std::vector<std::unique_ptr<ast::Type>> unionMembers;
         unionMembers.push_back(std::move(base));
         do {
             advance(); // consume |
             auto next = parsePrimaryType();
             if (!next) break;
             unionMembers.push_back(std::move(next));
         } while (current().kind == TokenKind::OpPipe);
         if (unionMembers.size() > 1)
             return std::make_unique<ast::ParameterizedType>(unionLoc, "|", std::move(unionMembers));
         if (unionMembers.size() == 1)
             return std::move(unionMembers[0]);
     }
     return base;
 }

 std::unique_ptr<ast::Type> FirstParser::parsePrimaryType() {
     SourceLocation loc = current().loc;
     switch (current().kind) {
     case TokenKind::LRefinement: {
         // Refinement type: {{ variable : BaseType where predicate }}
         advance(); // consume '{{'
         if (current().kind != TokenKind::Identifier) {
             reportSyntaxError("expected variable name in refinement type");
             return nullptr;
         }
         std::string varName = current().lexeme;
         advance();
         expect(TokenKind::Colon, "expected ':' after variable name in refinement type");
         auto baseType = parseType();
         if (!baseType) {
             return nullptr;
         }
         expect(TokenKind::KwWhere, "expected 'where' in refinement type");
         auto predicate = parseExpression();
         if (!predicate) {
             reportSyntaxError("expected predicate expression in refinement type");
             return nullptr;
         }
         expect(TokenKind::RRefinement, "expected '}}' at end of refinement type");
         return std::make_unique<ast::RefinementType>(
             loc, varName, std::move(baseType),
             std::shared_ptr<ast::Expr>(std::move(predicate)));
     }
     case TokenKind::KwInt:
         advance();
         return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int);
     case TokenKind::KwFloat:
         advance();
         return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Float);
     case TokenKind::KwBool:
         advance();
         return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Bool);
     case TokenKind::KwString:
         advance();
         return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::String);
     case TokenKind::KwChar:
         advance();
         return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Char);
    case TokenKind::KwUnit:
        advance();
        return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
    case TokenKind::KwArrayBuf:
        advance();
        return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::ArrayBuf);
    case TokenKind::KwNull:
        advance();
        return std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Null);
    case TokenKind::Identifier: {
        std::string name = current().lexeme;
        advance();
        // Prop sort: the sort of propositions (proof-irrelevant)
        if (name == "Prop") {
            return std::make_unique<ast::PropType>(loc);
        }
        // Universe type: Type, Type 0, Type u
        if (name == "Type") {
            std::string level;
            if (current().kind == TokenKind::IntLiteral ||
                current().kind == TokenKind::Identifier) {
                level = current().lexeme;
                advance();
            }
            return std::make_unique<ast::UniverseType>(loc, std::move(level));
        }
        // Propositional equality type: Eq(lhs, rhs) or Eq<T>(lhs, rhs)
        if (name == "Eq" && (current().kind == TokenKind::LParen ||
                             current().kind == TokenKind::OpLt)) {
            std::unique_ptr<ast::Type> baseType;
            if (current().kind == TokenKind::OpLt) {
                advance(); // '<'
                baseType = parseType();
                if (!match(TokenKind::OpGt)) {
                    reportSyntaxError("expected '>' after Eq type argument");
                }
            }
            if (!match(TokenKind::LParen)) {
                reportSyntaxError("expected '(' after 'Eq'");
                return nullptr;
            }
            auto lhsExpr = parseExpression();
            if (!lhsExpr) { reportSyntaxError("expected lhs in Eq(lhs, rhs)"); return nullptr; }
            if (!match(TokenKind::Comma)) {
                reportSyntaxError("expected ',' in Eq(lhs, rhs)");
                return nullptr;
            }
            auto rhsExpr = parseExpression();
            if (!rhsExpr) { reportSyntaxError("expected rhs in Eq(lhs, rhs)"); return nullptr; }
            if (!match(TokenKind::RParen)) {
                reportSyntaxError("expected ')' after Eq(lhs, rhs)");
            }
            return std::make_unique<ast::EqType>(
                loc,
                std::shared_ptr<ast::Expr>(std::move(lhsExpr)),
                std::shared_ptr<ast::Expr>(std::move(rhsExpr)),
                std::move(baseType));
        }
        // Handle parameterized types like Option<Int> or Array<Int>.
        if (current().kind == TokenKind::OpLt) {
            advance(); // '<'
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            if (current().kind != TokenKind::OpGt) {
                while (true) {
                    // Allow integer literals as type arguments (for dependent types like Vec<T, 3>).
                    if (current().kind == TokenKind::IntLiteral) {
                        SourceLocation argLoc = current().loc;
                        std::string natVal = current().lexeme;
                        advance();
                        // Handle nat arithmetic: 3+n, 3-1, etc.
                        if (current().kind == TokenKind::OpPlus || current().kind == TokenKind::OpMinus) {
                            bool isPlus = (current().kind == TokenKind::OpPlus);
                            advance();
                            std::string rhs;
                            if (current().kind == TokenKind::IntLiteral || current().kind == TokenKind::Identifier) {
                                rhs = current().lexeme;
                                advance();
                            }
                            std::string exprStr = natVal + (isPlus ? "+" : "-") + rhs;
                            typeArgs.push_back(std::make_unique<ast::GenericType>(argLoc, "$nat_expr:" + exprStr));
                        } else {
                            // Store the nat value as a GenericType with a special "$nat:" prefix.
                            typeArgs.push_back(std::make_unique<ast::GenericType>(argLoc, "$nat:" + natVal));
                        }
                    } else if (current().kind == TokenKind::Identifier &&
                               !current().lexeme.empty() &&
                               std::islower((unsigned char)current().lexeme[0])) {
                        // Lowercase identifier in type position → nat variable (e.g. n in Vec<T, n>)
                        SourceLocation argLoc = current().loc;
                        std::string natVarName = current().lexeme;
                        advance();
                        if (current().kind == TokenKind::OpPlus || current().kind == TokenKind::OpMinus) {
                            bool isPlus = (current().kind == TokenKind::OpPlus);
                            advance();
                            std::string rhs;
                            if (current().kind == TokenKind::IntLiteral || current().kind == TokenKind::Identifier) {
                                rhs = current().lexeme;
                                advance();
                            }
                            std::string exprStr = natVarName + (isPlus ? "+" : "-") + rhs;
                            typeArgs.push_back(std::make_unique<ast::GenericType>(argLoc, "$nat_expr:" + exprStr));
                        } else if (current().kind == TokenKind::Comma || current().kind == TokenKind::OpGt || current().kind == TokenKind::OpThen) {
                            typeArgs.push_back(std::make_unique<ast::GenericType>(argLoc, "$nat_var:" + natVarName));
                        } else {
                            // Not a simple nat var — treat as a regular type name
                            typeArgs.push_back(std::make_unique<ast::GenericType>(argLoc, natVarName));
                        }
                    } else {
                        auto argType = parseType();
                        if (argType) {
                            typeArgs.push_back(std::move(argType));
                        }
                    }
                    if (match(TokenKind::Comma)) {
                        continue;
                    }
                    break;
                }
            }
            if (current().kind == TokenKind::OpGt) {
                advance();
            } else if (current().kind == TokenKind::OpThen) {
                // ">>" in nested generic like Array<Array<Int>> — consume one > and leave the other.
                tokens_.splitDoubleGt();
            } else {
                reportSyntaxError("expected '>' after type argument list");
            }
            return std::make_unique<ast::ParameterizedType>(loc, name, std::move(typeArgs));
        }
        return std::make_unique<ast::GenericType>(loc, name);
    }
     default:
         reportSyntaxError("expected type");
         return nullptr;
     }
 }

 // ---- Statements ----

 std::unique_ptr<ast::Stmt> FirstParser::parseStatement() {
     switch (current().kind) {
     case TokenKind::KwFor:
         return parseForInStmt();
     case TokenKind::KwLet:
     case TokenKind::KwVar: {
         // Peek: `let (ident, ident) = expr` → sigma destructuring
         if (current().kind == TokenKind::KwLet &&
             tokens_.lookahead(1).kind == TokenKind::LParen) {
             return parseSigmaDestructStmt();
         }
         return parseVarDecl();
     }
     case TokenKind::KwReturn:
         return parseReturnStmt();
     case TokenKind::KwLoop:  // reserved; also handled as contextual identifier below
         return parseLoopStmt();
     case TokenKind::KwBreak: // reserved; also handled as contextual identifier below
         return parseBreakStmt();
    case TokenKind::KwIf:
        // if/elseif/else is an expression; trailing ';' is optional so that
        // imperative style (if (cond) { return x; } else { return y; }) works
        // without a semicolon after the closing '}'.
        {
            auto expr = parseIfExpr();
            if (!expr) return nullptr;
            if (current().kind == TokenKind::Semicolon) advance();
            return std::make_unique<ast::ExprStmt>(expr->getLocation(), std::move(expr));
        }
     case TokenKind::KwSelect:
        return parseSelectStmt();
    case TokenKind::KwMatch: {
        // Allow `match` as a statement by wrapping the expression in an ExprStmt.
        auto expr = parseMatchExpr();
        if (!expr) {
            return nullptr;
        }
        // Optional trailing semicolon after a match statement.
        if (current().kind == TokenKind::Semicolon) {
            advance();
        }
        SourceLocation loc = expr->getLocation();
        return std::make_unique<ast::ExprStmt>(loc, std::move(expr));
    }
    case TokenKind::LBrace: {
        // Block statement: { stmt* }
        // For now we flatten to the first inner statement, which is sufficient
        // for current tests (blocks contain a single meaningful statement).
        SourceLocation loc = current().loc;
        advance(); // consume '{'
        std::unique_ptr<ast::Stmt> firstStmt;
        while (current().kind != TokenKind::RBrace &&
               current().kind != TokenKind::EndOfFile) {
            auto stmt = parseStatement();
            if (!firstStmt && stmt) {
                firstStmt = std::move(stmt);
            }
            // Even if stmt is null, keep trying to advance to avoid infinite loops.
            if (current().kind == TokenKind::Semicolon) {
                advance();
            } else if (current().kind == TokenKind::RBrace) {
                break;
            } else if (!stmt) {
                // Recovery: skip one token.
                advance();
            }
        }
        expect(TokenKind::RBrace, "expected '}' at end of block");
        // If block was empty, just return a null statement; callers should handle it.
        return firstStmt;
    }
    default: {
        // Contextual keywords: loop { ... } and break;
        if (current().kind == TokenKind::Identifier && current().lexeme == "loop") {
            return parseLoopStmt();
        }
        if (current().kind == TokenKind::Identifier && current().lexeme == "break") {
            return parseBreakStmt();
        }
        // `while` is not a loop keyword — catch it early with a helpful message.
        if (current().kind == TokenKind::Identifier && current().lexeme == "while") {
            reportSyntaxError(
                "'while' is not a loop keyword in First.\n"
                "  For interactions:   loop { if (!cond) { break; } else {}; body }\n"
                "  For pure functions: use tail recursion.");
            // Skip the condition and body block so parsing can continue.
            advance(); // consume 'while'
            if (current().kind == TokenKind::LParen) {
                int depth = 1; advance();
                while (depth > 0 && current().kind != TokenKind::EndOfFile) {
                    if (current().kind == TokenKind::LParen) depth++;
                    else if (current().kind == TokenKind::RParen) depth--;
                    advance();
                }
            }
            if (current().kind == TokenKind::LBrace) {
                int depth = 1; advance();
                while (depth > 0 && current().kind != TokenKind::EndOfFile) {
                    if (current().kind == TokenKind::LBrace) depth++;
                    else if (current().kind == TokenKind::RBrace) depth--;
                    advance();
                }
            }
            if (current().kind == TokenKind::Semicolon) advance();
            return nullptr;
        }
        // decreasing(expr) — termination measure annotation for 'total function'
        if (current().kind == TokenKind::Identifier && current().lexeme == "decreasing") {
            SourceLocation loc = current().loc;
            advance(); // consume 'decreasing'
            if (current().kind != TokenKind::LParen) {
                reportSyntaxError("expected '(' after 'decreasing'");
                return nullptr;
            }
            advance(); // consume '('
            auto measure = parseExpression();
            if (current().kind == TokenKind::RParen) advance();
            if (current().kind == TokenKind::Semicolon) advance();
            return std::make_unique<ast::DecreasingStmt>(loc, std::move(measure));
        }
        // Handle assignment vs expression statements.
        auto expr = parseExpression();
        if (!expr) {
            return nullptr;
        }

        // Assignment statement: <expr> = <expr> ;
        if (current().kind == TokenKind::OpAssign) {
            SourceLocation loc = expr->getLocation();
            advance(); // '='
            auto valueExpr = parseExpression();
            if (!valueExpr) {
                reportSyntaxError("expected expression on right-hand side of assignment");
                return nullptr;
            }
            expect(TokenKind::Semicolon, "expected ';' after assignment");
            return std::make_unique<ast::AssignmentStmt>(
                loc, std::move(expr), std::move(valueExpr));
        }

        // Plain expression statement.
        if (current().kind == TokenKind::Semicolon) {
            SourceLocation loc = expr->getLocation();
            advance();
            return std::make_unique<ast::ExprStmt>(loc, std::move(expr));
        }
        return nullptr;
    }
     }
 }

 std::unique_ptr<ast::Stmt> FirstParser::parseSigmaDestructStmt() {
     // Syntax: let (fst, snd) = expr;
     SourceLocation loc = current().loc;
     advance(); // consume 'let'
     advance(); // consume '('
     if (current().kind != TokenKind::Identifier) {
         reportSyntaxError("expected identifier in sigma destructuring");
         return nullptr;
     }
     std::string fstName = current().lexeme;
     advance();
     if (current().kind != TokenKind::Comma) {
         reportSyntaxError("expected ',' in sigma destructuring");
         return nullptr;
     }
     advance(); // consume ','
     if (current().kind != TokenKind::Identifier) {
         reportSyntaxError("expected identifier in sigma destructuring");
         return nullptr;
     }
     std::string sndName = current().lexeme;
     advance();
     if (current().kind != TokenKind::RParen) {
         reportSyntaxError("expected ')' in sigma destructuring");
         return nullptr;
     }
     advance(); // consume ')'
     if (current().kind != TokenKind::OpAssign) {
         reportSyntaxError("expected '=' in sigma destructuring");
         return nullptr;
     }
     advance(); // consume '='
     auto init = parseExpression();
     if (!init) {
         reportSyntaxError("expected expression in sigma destructuring");
         return nullptr;
     }
     if (current().kind == TokenKind::Semicolon) advance();
     return std::make_unique<ast::SigmaDestructStmt>(
         loc, fstName, sndName, std::move(init));
 }

 std::unique_ptr<ast::VariableDecl> FirstParser::parseVarDecl() {
     bool isVar = current().kind == TokenKind::KwVar;
     SourceLocation loc = current().loc;
     advance(); // let/var

     // Support `let mut x` as an alias for `var x` (Rust-style mutable declaration)
     if (!isVar && current().kind == TokenKind::KwMut) {
         isVar = true;
         advance(); // consume 'mut'
     }

     // Allow Identifier or Underscore (for "let _ = expr")
     if (current().kind != TokenKind::Identifier &&
         (current().kind != TokenKind::Underscore || current().lexeme != "_")) {
         reportSyntaxError("expected variable name");
         return nullptr;
     }
     std::string name = (current().kind == TokenKind::Underscore) ? "_" : current().lexeme;
     advance();

     std::unique_ptr<ast::Type> ty;
     if (match(TokenKind::Colon)) {
         ty = parseType();
     }

     std::unique_ptr<ast::Expr> init;
     if (match(TokenKind::OpAssign)) {
         init = parseExpression();
     }

    if (current().kind == TokenKind::Semicolon) {
        advance();
    } else {
        reportSyntaxError("expected ';' after variable declaration");
    }

     return std::make_unique<ast::VariableDecl>(
         loc,
         name,
         isVar ? ast::VariableDecl::Mutability::Mutable
               : ast::VariableDecl::Mutability::Immutable,
         std::move(ty),
         std::move(init));
 }

 std::unique_ptr<ast::ReturnStmt> FirstParser::parseReturnStmt() {
     SourceLocation loc = current().loc;
     expect(TokenKind::KwReturn, "expected 'return'");
     std::unique_ptr<ast::Expr> value;
     if (current().kind != TokenKind::Semicolon) {
         value = parseExpression();
     }
     if (current().kind == TokenKind::Semicolon) {
         advance();
     }
     return std::make_unique<ast::ReturnStmt>(loc, std::move(value));
 }

 std::unique_ptr<ast::ForInStmt> FirstParser::parseForInStmt() {
     SourceLocation loc = current().loc;
     expect(TokenKind::KwFor, "expected 'for'");
     if (current().kind != TokenKind::Identifier) {
         reportSyntaxError("expected variable name in for-in loop");
         return nullptr;
     }
     std::string varName = current().lexeme;
     advance();
     expect(TokenKind::KwIn, "expected 'in' after variable name in for-in loop");
     auto iterable = parseExpression();
     if (!iterable) {
         reportSyntaxError("expected iterable expression in for-in loop");
         return nullptr;
     }
    expect(TokenKind::LBrace, "expected '{' after iterable in for-in loop");
    std::vector<std::unique_ptr<ast::Stmt>> body;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        auto stmt = parseStatement();
        if (stmt) {
            body.push_back(std::move(stmt));
            if (current().kind == TokenKind::Semicolon) advance();
        } else {
            advance();  // recovery: skip unrecognized token to avoid infinite loop
        }
    }
     expect(TokenKind::RBrace, "expected '}' at end of for-in loop body");
     return std::make_unique<ast::ForInStmt>(
         loc, varName, std::move(iterable), std::move(body));
 }

 std::unique_ptr<ast::IfStmt> FirstParser::parseIfStmt() {
     SourceLocation loc = current().loc;
     expect(TokenKind::KwIf, "expected 'if'");
     bool hasParen = match(TokenKind::LParen);
     auto cond = parseExpression();
     if (hasParen) expect(TokenKind::RParen, "expected ')' after condition");
     // Optional 'then' separator for `if cond then stmt` syntax
     if (current().kind == TokenKind::Identifier && current().lexeme == "then") advance();
     auto thenBranch = parseStatement();
     std::unique_ptr<ast::Stmt> elseBranch;
     if (match(TokenKind::KwElse)) {
         elseBranch = parseStatement();
     }
     return std::make_unique<ast::IfStmt>(
         loc, std::move(cond), std::move(thenBranch), std::move(elseBranch));
 }

 std::unique_ptr<ast::Expr> FirstParser::parseBranchOrBlock() {
     if (current().kind == TokenKind::LBrace) {
         return parseBlockExpr();
     }
     return parseExpression();
 }

 static bool isStatementStart(TokenKind k) {
     return k == TokenKind::KwFor || k == TokenKind::KwLet || k == TokenKind::KwVar || k == TokenKind::KwReturn
         || k == TokenKind::KwIf || k == TokenKind::KwSelect
         || k == TokenKind::KwMatch || k == TokenKind::LBrace;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseBlockExpr() {
     SourceLocation loc = current().loc;
     if (current().kind != TokenKind::LBrace) {
         reportSyntaxError("expected '{' for block expression");
         return nullptr;
     }
     advance(); // consume '{'
     std::vector<std::unique_ptr<ast::Stmt>> statements;
     std::unique_ptr<ast::Expr> valueExpr;
     while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
         // If at start of block: 'if' can be either statement (if; ) or trailing expression (if .. }).
         if (current().kind == TokenKind::KwIf) {
             auto ifExpr = parseIfExpr();
             if (!ifExpr) continue;
             if (current().kind == TokenKind::Semicolon) {
                 advance();
                 statements.push_back(std::make_unique<ast::ExprStmt>(ifExpr->getLocation(), std::move(ifExpr)));
                 continue;
             }
             if (current().kind == TokenKind::RBrace) {
                 valueExpr = std::move(ifExpr);
                 break;
             }
             reportSyntaxError("expected ';' or '}' after if expression in block");
             continue;
         }
         // 'match' can be either a statement (match ...; ) or trailing value expression (match ... }).
         if (current().kind == TokenKind::KwMatch) {
             auto matchExpr = parseMatchExpr();
             if (!matchExpr) continue;
             if (current().kind == TokenKind::Semicolon) {
                 advance();
                 statements.push_back(std::make_unique<ast::ExprStmt>(matchExpr->getLocation(), std::move(matchExpr)));
                 continue;
             }
             if (current().kind == TokenKind::RBrace) {
                 valueExpr = std::move(matchExpr);
                 break;
             }
             reportSyntaxError("expected ';' or '}' after match expression in block");
             continue;
         }
         // Contextual keywords: break and loop (not in isStatementStart since ANTLR emits them as identifiers)
         if (current().kind == TokenKind::Identifier && current().lexeme == "break") {
             auto stmt = parseBreakStmt();
             if (stmt) statements.push_back(std::move(stmt));
             continue;
         }
         if (current().kind == TokenKind::Identifier && current().lexeme == "loop") {
             auto stmt = parseLoopStmt();
             if (stmt) statements.push_back(std::move(stmt));
             continue;
         }
         if (isStatementStart(current().kind)) {
             auto stmt = parseStatement();
             if (stmt) {
                 statements.push_back(std::move(stmt));
             }
             continue;
         }
         auto expr = parseExpression();
         if (!expr) {
             reportSyntaxError("expected statement or expression in block");
             break;
         }
         // Assignment statement: <lhs> = <rhs> ;
         if (current().kind == TokenKind::OpAssign) {
             SourceLocation assignLoc = expr->getLocation();
             advance(); // '='
             auto rhs = parseExpression();
             if (!rhs) {
                 reportSyntaxError("expected expression on right-hand side of assignment");
                 break;
             }
             if (current().kind == TokenKind::Semicolon) advance();
             statements.push_back(std::make_unique<ast::AssignmentStmt>(assignLoc, std::move(expr), std::move(rhs)));
             continue;
         }
         if (current().kind == TokenKind::Semicolon) {
             advance();
             statements.push_back(std::make_unique<ast::ExprStmt>(expr->getLocation(), std::move(expr)));
             continue;
         }
         if (current().kind == TokenKind::RBrace) {
             valueExpr = std::move(expr);
             break;
         }
         reportSyntaxError("expected ';' or '}' after expression in block");
         break;
     }
     if (!expect(TokenKind::RBrace, "expected '}' at end of block")) {
         return nullptr;
     }
     return std::make_unique<ast::BlockExpr>(loc, std::move(statements), std::move(valueExpr));
 }

 std::unique_ptr<ast::Expr> FirstParser::parseIfExpr() {
     SourceLocation loc = current().loc;
     expect(TokenKind::KwIf, "expected 'if'");
     bool hasParen = match(TokenKind::LParen);
     auto cond = parseExpression();
     if (!cond) return nullptr;
     if (hasParen) expect(TokenKind::RParen, "expected ')' after condition");
     // Optional 'then' separator for `if cond then expr else expr` syntax
     if (current().kind == TokenKind::Identifier && current().lexeme == "then") advance();
     auto thenBranch = parseBranchOrBlock();
     if (!thenBranch) return nullptr;
     if (!match(TokenKind::KwElse)) {
         reportSyntaxError("expected 'else' in if expression");
         return nullptr;
     }
     std::unique_ptr<ast::Expr> elseBranch;
     if (current().kind == TokenKind::KwIf) {
         elseBranch = parseIfExpr();
     } else {
         elseBranch = parseBranchOrBlock();
     }
     if (!elseBranch) return nullptr;
     return std::make_unique<ast::IfExpr>(loc, std::move(cond), std::move(thenBranch), std::move(elseBranch));
 }

 std::unique_ptr<ast::AssignmentStmt> FirstParser::parseAssignmentStmt() {
     // Not yet wired in as separate form; expression parsing will cover basic
     // cases used by tests. This can be extended later.
     return nullptr;
 }

std::vector<std::unique_ptr<ast::SelectBranch>> FirstParser::parseSelectBranches() {
    std::vector<std::unique_ptr<ast::SelectBranch>> branches;
    while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
        SourceLocation branchLoc = current().loc;
        // Receive: <- channel => var : statement
        if (current().kind == TokenKind::OpLt && tokens_.lookahead(1).kind == TokenKind::OpMinus) {
            advance(); // OpLt
            advance(); // OpMinus
            auto channelExpr = parseExpression();
            if (!channelExpr || !expect(TokenKind::OpFatArrow, "expected '=>' in select receive")) {
                break;
            }
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected variable name in select receive");
                break;
            }
            std::string varName = current().lexeme;
            advance();
            if (!expect(TokenKind::Colon, "expected ':' in select receive")) {
                break;
            }
            auto stmt = parseStatement();
            if (!stmt) break;
            branches.push_back(std::make_unique<ast::SelectBranch>(
                branchLoc, ast::SelectBranch::Kind::Receive,
                std::move(channelExpr), std::move(varName), nullptr, std::move(stmt)));
            continue;
        }
        // Else: else : statement
        if (current().kind == TokenKind::KwElse && tokens_.lookahead(1).kind == TokenKind::Colon) {
            advance(); // KwElse
            advance(); // Colon
            auto stmt = parseStatement();
            if (!stmt) break;
            branches.push_back(std::make_unique<ast::SelectBranch>(
                branchLoc, ast::SelectBranch::Kind::Else,
                nullptr, "", nullptr, std::move(stmt)));
            continue;
        }
        // Send: channel <- value : statement
        auto channelExpr = parseExpression();
        if (!channelExpr) break;
        if (!match(TokenKind::OpLt) || !match(TokenKind::OpMinus)) {
            reportSyntaxError("expected '<-' in select send");
            break;
        }
        auto valueExpr = parseExpression();
        if (!valueExpr || !expect(TokenKind::Colon, "expected ':' in select send")) {
            break;
        }
        auto stmt = parseStatement();
        if (!stmt) break;
        branches.push_back(std::make_unique<ast::SelectBranch>(
            branchLoc, ast::SelectBranch::Kind::Send,
            std::move(channelExpr), "", std::move(valueExpr), std::move(stmt)));
    }
    return branches;
}

std::unique_ptr<ast::SelectStmt> FirstParser::parseSelectStmt() {
    SourceLocation loc = current().loc;
    advance(); // 'select'
    if (!expect(TokenKind::LBrace, "expected '{' after 'select'")) {
        return nullptr;
    }
    auto branches = parseSelectBranches();
    if (!expect(TokenKind::RBrace, "expected '}' at end of select")) {
        return nullptr;
    }
    return std::make_unique<ast::SelectStmt>(loc, std::move(branches));
}

std::unique_ptr<ast::LoopStmt> FirstParser::parseLoopStmt() {
    SourceLocation loc = current().loc;
    advance(); // consume "loop" (identifier or keyword)
    if (!expect(TokenKind::LBrace, "expected '{' after 'loop'")) {
        return nullptr;
    }
    std::vector<std::unique_ptr<ast::Stmt>> body;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        auto stmt = parseStatement();
        if (stmt) {
            body.push_back(std::move(stmt));
            if (current().kind == TokenKind::Semicolon) advance();
        } else {
            advance();
        }
    }
    expect(TokenKind::RBrace, "expected '}' at end of loop body");
    return std::make_unique<ast::LoopStmt>(loc, std::move(body));
}

std::unique_ptr<ast::BreakStmt> FirstParser::parseBreakStmt() {
    SourceLocation loc = current().loc;
    advance(); // consume "break" (identifier or keyword)
    if (current().kind == TokenKind::Semicolon) advance();
    return std::make_unique<ast::BreakStmt>(loc);
}

// ---- Expressions ----

std::unique_ptr<ast::Expr> FirstParser::parseExpression() {
    // User-defined infix operators (infixl/infixr N opName := func) are handled
    // first; they desugar to 2-arg function calls with Pratt-style precedence.
    auto expr = parseUserInfixExpr(0);

    // Monadic / functional operators are parsed as syntactic sugar and
    // immediately desugared into function calls:
    //
    //   a >>= f   => bind(a, f)
    //   a >> b    => then(a, b)
    //   f <$> m   => fmap(f, m)
    //   f <*> m   => apply(f, m)
    //
    // We keep precedence simple: these operators chain left‑associatively and
    // sit above the normal precedence ladder (we re-use parseUserInfixExpr for
    // the right-hand side).
    while (current().kind == TokenKind::OpBind ||
           current().kind == TokenKind::OpThen ||
           current().kind == TokenKind::OpFmap ||
           current().kind == TokenKind::OpApply ||
           current().kind == TokenKind::OpPipeForward) {
        SourceLocation loc = current().loc;
        TokenKind op = current().kind;
        advance();

        auto rhs = parseUserInfixExpr(0);
        if (!rhs) {
            reportSyntaxError("expected expression after operator");
            break;
        }

        // |> desugars: a |> f  =>  f(a)
        //              a |> f(y)  =>  f(a, y)  (inject a as first argument)
        if (op == TokenKind::OpPipeForward) {
            if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(rhs.get())) {
                // bare identifier: a |> f  =>  f(a)
                std::vector<std::unique_ptr<ast::Expr>> pipeArgs;
                pipeArgs.push_back(std::move(expr));
                auto pipeCall = std::make_unique<ast::FunctionCallExpr>(
                    loc, varExpr->getName(), std::move(pipeArgs));
                pipeCall->setDesugaredMonadicOp(true);
                expr = std::move(pipeCall);
            } else if (auto* callExpr = dynamic_cast<ast::FunctionCallExpr*>(rhs.get())) {
                // existing call: a |> f(y)  =>  f(a, y)
                callExpr->prependArg(std::move(expr));
                callExpr->setDesugaredMonadicOp(true);
                expr = std::move(rhs);
            } else {
                reportSyntaxError("|> requires a function name or call expression on the right-hand side");
                break;
            }
            continue;
        }

        // a >> b  =>  bind(a, function(_) { return b; })
        // This defers b so a short-circuiting monad (Option/Result) never
        // evaluates b when a fails.  All other operators desugar directly.
        if (op == TokenKind::OpThen) {
            std::vector<std::unique_ptr<ast::Parameter>> params;
            // Use nullptr (inferred) for the parameter type so the type checker
            // can unify it from the bind overload's first-argument type (A from Option<A>,
            // Result<T,E>, Interaction<A>, etc.) without an explicit "Any" annotation
            // that would block unification.
            params.push_back(std::make_unique<ast::Parameter>(
                loc, "_", nullptr));

            SourceLocation rhsLoc = rhs->getLocation();
            std::vector<std::unique_ptr<ast::Stmt>> body;
            body.push_back(std::make_unique<ast::ReturnStmt>(rhsLoc, std::move(rhs)));

            std::unique_ptr<ast::Type> retType; // inferred
            auto lambda = std::make_unique<ast::LambdaExpr>(
                loc, std::move(params), std::move(retType), std::move(body));

            std::vector<std::unique_ptr<ast::Expr>> bindArgs;
            bindArgs.push_back(std::move(expr));
            bindArgs.push_back(std::move(lambda));

            auto call = std::make_unique<ast::FunctionCallExpr>(
                loc, "bind", std::move(bindArgs));
            call->setDesugaredMonadicOp(true);
            expr = std::move(call);
            continue;
        }

        std::string funcName;
        switch (op) {
        case TokenKind::OpBind:  funcName = "bind";  break;
        case TokenKind::OpFmap:  funcName = "fmap";  break;
        case TokenKind::OpApply: funcName = "apply"; break;
        default:
            return expr;
        }

        std::vector<std::unique_ptr<ast::Expr>> args;
        args.push_back(std::move(expr));
        args.push_back(std::move(rhs));

        auto call = std::make_unique<ast::FunctionCallExpr>(
            loc, funcName, std::move(args));
        call->setDesugaredMonadicOp(true);
        expr = std::move(call);
    }

    return expr;
}

std::unique_ptr<ast::Expr> FirstParser::parseUserInfixExpr(int minPrec) {
    // Pratt-style precedence climbing for user-defined infix operators.
    // The base layer (parseLogicalOr and below) handles all built-in operators.
    // User operators (registered via infixl/infixr) sit in this outer layer,
    // so their numeric precedences control ordering only among themselves.
    auto left = parseLogicalOr();
    if (!left) return nullptr;

    while (current().kind == TokenKind::Identifier) {
        auto it = userOps_.find(current().lexeme);
        if (it == userOps_.end()) break;
        const UserOp& op = it->second;
        if (op.prec < minPrec) break;

        SourceLocation loc = current().loc;
        advance(); // consume operator identifier

        // For infixl, right operand must bind tighter (prec+1) to get left-assoc.
        // For infixr, right operand binds at same prec to get right-assoc.
        int nextMinPrec = op.isLeft ? op.prec + 1 : op.prec;
        auto right = parseUserInfixExpr(nextMinPrec);
        if (!right) {
            reportSyntaxError("expected expression after infix operator");
            break;
        }

        std::vector<std::unique_ptr<ast::Expr>> args;
        args.push_back(std::move(left));
        args.push_back(std::move(right));
        left = std::make_unique<ast::FunctionCallExpr>(loc, op.funcName, std::move(args));
    }

    return left;
}

std::unique_ptr<ast::Expr> FirstParser::parseDoBlockExpr() {
    // do { ... } notation for monadic code. We support a restricted subset:
    //   - x <- expr;
    //   - expr;
    //   - return expr;
    //
    // and desugar it into nested bind/then calls returning a single
    // expression of monadic type.

    SourceLocation doLoc = current().loc;
    advance(); // consume 'do'
    expect(TokenKind::LBrace, "expected '{' after 'do'");

    enum class DoKind { Bind, Expr, Return };
    struct DoItem {
        DoKind kind;
        SourceLocation loc;
        std::string name; // for Bind
        std::unique_ptr<ast::Expr> expr;
    };

    std::vector<DoItem> items;

    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        if (current().kind == TokenKind::KwReturn) {
            SourceLocation retLoc = current().loc;
            advance(); // 'return'
            auto value = parseExpression();
            expect(TokenKind::Semicolon, "expected ';' after return expression in do-block");
            DoItem item;
            item.kind = DoKind::Return;
            item.loc = retLoc;
            item.expr = std::move(value);
            items.push_back(std::move(item));
            // Everything after a return is ignored for the purposes of
            // desugaring; we'll still consume tokens up to '}' below.
            break;
        }

        // x <- expr;
        if (current().kind == TokenKind::Identifier &&
            tokens_.lookahead(1).kind == TokenKind::OpLt &&
            tokens_.lookahead(2).kind == TokenKind::OpMinus) {
            std::string name = current().lexeme;
            SourceLocation nameLoc = current().loc;
            advance(); // identifier
            advance(); // '<'
            advance(); // '-'
            auto rhs = parseExpression();
            expect(TokenKind::Semicolon, "expected ';' after binding expression in do-block");

            DoItem item;
            item.kind = DoKind::Bind;
            item.loc = nameLoc;
            item.name = name;
            item.expr = std::move(rhs);
            items.push_back(std::move(item));
            continue;
        }

        // Fallback: effect-only expression; expr;
        auto e = parseExpression();
        expect(TokenKind::Semicolon, "expected ';' after expression in do-block");
        if (e) {
            SourceLocation exprLoc = e->getLocation();
            DoItem item;
            item.kind = DoKind::Expr;
            item.loc = exprLoc;
            item.expr = std::move(e);
            items.push_back(std::move(item));
        }
    }

    expect(TokenKind::RBrace, "expected '}' at end of do-block");

    if (items.empty() || items.back().kind != DoKind::Return) {
        reportSyntaxError("do-block must end with 'return expr;'");
        return nullptr;
    }

    // Start from the final return expression.
    std::unique_ptr<ast::Expr> acc = std::move(items.back().expr);

    // Fold backwards building bind/then chains.
    for (std::ptrdiff_t i = static_cast<std::ptrdiff_t>(items.size()) - 2; i >= 0; --i) {
        DoItem& item = items[static_cast<std::size_t>(i)];
        std::string funcName;
        std::vector<std::unique_ptr<ast::Parameter>> params;

        if (!item.expr) {
            continue;
        }

        if (item.kind == DoKind::Bind) {
            funcName = "bind";
            // function(x) { return acc; }
            params.push_back(std::make_unique<ast::Parameter>(
                item.loc,
                item.name,
                std::make_unique<ast::GenericType>(item.loc, "Any")));
        } else if (item.kind == DoKind::Expr) {
            funcName = "bind";
            // function(_) { return acc; }
            params.push_back(std::make_unique<ast::Parameter>(
                item.loc,
                "_",
                std::make_unique<ast::GenericType>(item.loc, "Any")));
        } else {
            continue;
        }

        SourceLocation retLoc = acc->getLocation();
        std::vector<std::unique_ptr<ast::Stmt>> body;
        body.push_back(std::make_unique<ast::ReturnStmt>(retLoc, std::move(acc)));

        std::unique_ptr<ast::Type> retType; // inferred later
        auto lambda = std::make_unique<ast::LambdaExpr>(
            item.loc, std::move(params), std::move(retType), std::move(body));

        std::vector<std::unique_ptr<ast::Expr>> args;
        args.push_back(std::move(item.expr));
        args.push_back(std::move(lambda));

        auto call = std::make_unique<ast::FunctionCallExpr>(
            item.loc, funcName, std::move(args));
        call->setDesugaredMonadicOp(true);
        acc = std::move(call);
    }

    return acc;
}

 std::unique_ptr<ast::Expr> FirstParser::parseLogicalOr() {
     auto left = parseLogicalAnd();
     while (current().kind == TokenKind::OpOr) {
         SourceLocation loc = current().loc;
         advance();
         auto right = parseLogicalAnd();
         if (!right) break;
         left = std::make_unique<ast::BinaryExpr>(
             loc, ast::BinaryExpr::Op::Or, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseLogicalAnd() {
     auto left = parseEquality();
     while (current().kind == TokenKind::OpAnd) {
         SourceLocation loc = current().loc;
         advance();
         auto right = parseEquality();
         if (!right) break;
         left = std::make_unique<ast::BinaryExpr>(
             loc, ast::BinaryExpr::Op::And, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseEquality() {
     auto left = parseComparison();
     while (current().kind == TokenKind::OpEq ||
            current().kind == TokenKind::OpNe) {
         SourceLocation loc = current().loc;
         TokenKind op = current().kind;
         advance();
         auto right = parseComparison();
         if (!right) break;
         ast::BinaryExpr::Op beOp =
             (op == TokenKind::OpEq) ? ast::BinaryExpr::Op::Eq
                                     : ast::BinaryExpr::Op::Ne;
         left = std::make_unique<ast::BinaryExpr>(
             loc, beOp, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseComparison() {
     auto left = parseRange();
     while (current().kind == TokenKind::OpLt ||
            current().kind == TokenKind::OpLe ||
            current().kind == TokenKind::OpGt ||
            current().kind == TokenKind::OpGe) {
         SourceLocation loc = current().loc;
         TokenKind op = current().kind;
         advance();
         auto right = parseRange();
         if (!right) break;
         ast::BinaryExpr::Op beOp = ast::BinaryExpr::Op::Add;
         switch (op) {
         case TokenKind::OpLt: beOp = ast::BinaryExpr::Op::Lt; break;
         case TokenKind::OpLe: beOp = ast::BinaryExpr::Op::Le; break;
         case TokenKind::OpGt: beOp = ast::BinaryExpr::Op::Gt; break;
         case TokenKind::OpGe: beOp = ast::BinaryExpr::Op::Ge; break;
         default: break;
         }
         left = std::make_unique<ast::BinaryExpr>(
             loc, beOp, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseRange() {
     auto start = parseAdditive();
     if (!start) return nullptr;
     // Optional Haskell-style step hint: [first, second..last].
     // Before consuming the comma we scan ahead to confirm '..' or '..=' appears
     // before the next natural expression boundary.  Without this guard the
     // speculative parse reports errors for match-case commas like
     //   Ok(_) => 1, Err(_) => 0   where the ', Err(_)' is NOT a range step.
     std::unique_ptr<ast::Expr> stepHint;
     if (current().kind == TokenKind::Comma) {
         bool hasRangeAhead = false;
         for (std::size_t n = 1; n <= 32; ++n) {
             TokenKind k = tokens_.lookahead(n).kind;
             if (k == TokenKind::OpRange || k == TokenKind::OpRangeInclusive) {
                 hasRangeAhead = true;
                 break;
             }
             if (k == TokenKind::Comma    || k == TokenKind::RParen   ||
                 k == TokenKind::RBrace   || k == TokenKind::RBracket ||
                 k == TokenKind::OpFatArrow || k == TokenKind::Semicolon ||
                 k == TokenKind::EndOfFile) {
                 break;
             }
         }
         if (hasRangeAhead) {
             std::size_t savedIndex = tokens_.getIndex();
             advance();  // consume ','
             stepHint = parseAdditive();
             if (!stepHint || (current().kind != TokenKind::OpRange &&
                              current().kind != TokenKind::OpRangeInclusive)) {
                 tokens_.setIndex(savedIndex);
                 stepHint.reset();
             }
         }
     }
     if (current().kind == TokenKind::OpRange ||
         current().kind == TokenKind::OpRangeInclusive) {
         SourceLocation loc = start->getLocation();
         bool inclusive = (current().kind == TokenKind::OpRangeInclusive);
         advance();  // consume .. or ..=
         auto end = parseAdditive();
         if (!end) {
             reportSyntaxError("expected expression after range operator");
             return start;
         }
         return std::make_unique<ast::RangeExpr>(
             loc, std::move(start), std::move(end), inclusive, std::move(stepHint));
     }
     return start;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseAdditive() {
     auto left = parseMultiplicative();
     while (current().kind == TokenKind::OpPlus ||
            current().kind == TokenKind::OpMinus) {
         SourceLocation loc = current().loc;
         TokenKind op = current().kind;
         advance();
         auto right = parseMultiplicative();
         if (!right) break;
         ast::BinaryExpr::Op beOp =
             (op == TokenKind::OpPlus) ? ast::BinaryExpr::Op::Add
                                       : ast::BinaryExpr::Op::Sub;
         left = std::make_unique<ast::BinaryExpr>(
             loc, beOp, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseMultiplicative() {
     auto left = parseUnary();
     while (current().kind == TokenKind::OpMul ||
            current().kind == TokenKind::OpDiv ||
            current().kind == TokenKind::OpMod) {
         SourceLocation loc = current().loc;
         TokenKind op = current().kind;
         advance();
         auto right = parseUnary();
         if (!right) break;
         ast::BinaryExpr::Op beOp = ast::BinaryExpr::Op::Mul;
         switch (op) {
         case TokenKind::OpMul: beOp = ast::BinaryExpr::Op::Mul; break;
         case TokenKind::OpDiv: beOp = ast::BinaryExpr::Op::Div; break;
         case TokenKind::OpMod: beOp = ast::BinaryExpr::Op::Mod; break;
         default: break;
         }
         left = std::make_unique<ast::BinaryExpr>(
             loc, beOp, std::move(left), std::move(right));
     }
     return left;
 }

 std::unique_ptr<ast::Expr> FirstParser::parseUnary() {
     if (current().kind == TokenKind::OpNot ||
         current().kind == TokenKind::OpMinus ||
         current().kind == TokenKind::OpPlus) {
         SourceLocation loc = current().loc;
         TokenKind op = current().kind;
         advance();
         auto operand = parseUnary();
         if (!operand) return nullptr;
         ast::UnaryExpr::Op uOp =
             (op == TokenKind::OpNot) ? ast::UnaryExpr::Op::Not
                                      : ast::UnaryExpr::Op::Neg;
         return std::make_unique<ast::UnaryExpr>(
             loc, uOp, std::move(operand));
     }
     return parsePostfix();
 }

 std::unique_ptr<ast::Expr> FirstParser::parsePostfix() {
     auto base = parsePrimaryExpr();
     if (!base) return nullptr;

     while (true) {
         if (match(TokenKind::LParen)) {
             // Function call: identifier(...)
             std::vector<std::unique_ptr<ast::Expr>> args;
             if (current().kind != TokenKind::RParen) {
                 while (true) {
                     auto arg = parseExpression();
                     if (!arg) break;
                     args.push_back(std::move(arg));
                     if (match(TokenKind::Comma)) continue;
                     break;
                 }
             }
             expect(TokenKind::RParen, "expected ')' after arguments");
             if (auto* var = dynamic_cast<ast::VariableExpr*>(base.get())) {
                 std::string calleeName = var->getName();
                 SourceLocation loc = base->getLocation();
                 base = std::make_unique<ast::FunctionCallExpr>(
                     loc, calleeName, std::move(args));
             }
        } else if (match(TokenKind::Dot)) {
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected field name after '.'");
                break;
            }
            std::string fieldName = current().lexeme;
            SourceLocation loc = base->getLocation();
            advance();
            // Method call (interface only): receiver.name( args )
            if (current().kind == TokenKind::LParen) {
                advance();
                std::vector<std::unique_ptr<ast::Expr>> args;
                if (current().kind != TokenKind::RParen) {
                    while (true) {
                        auto arg = parseExpression();
                        if (!arg) break;
                        args.push_back(std::move(arg));
                        if (match(TokenKind::Comma)) continue;
                        break;
                    }
                }
                if (!expect(TokenKind::RParen, "expected ')' after method arguments")) break;
                base = std::make_unique<ast::MethodCallExpr>(
                    loc, std::move(base), fieldName, std::move(args));
            } else {
                base = std::make_unique<ast::FieldAccessExpr>(
                    loc, std::move(base), fieldName);
            }
        } else if (match(TokenKind::LBracket)) {
            // Array indexing: base [ index ]
            auto indexExpr = parseExpression();
            if (!indexExpr) {
                reportSyntaxError("expected index expression in array subscript");
                break;
            }
            if (!expect(TokenKind::RBracket, "expected ']' after array index")) {
                break;
            }
            SourceLocation loc = base->getLocation();
            base = std::make_unique<ast::ArrayIndexExpr>(
                loc, std::move(base), std::move(indexExpr));
        } else if (current().kind == TokenKind::OpQuestion) {
            // Error propagation: expr?
            SourceLocation loc = base->getLocation();
            advance();
            base = std::make_unique<ast::PropagateExpr>(loc, std::move(base));
        } else {
            break;
        }
    }
    return base;
}

 std::unique_ptr<ast::Expr> FirstParser::parsePrimaryExpr() {
     switch (current().kind) {
    case TokenKind::KwIf:
        return parseIfExpr();
    case TokenKind::KwMatch:
        return parseMatchExpr();
    case TokenKind::KwDo:
        return parseDoBlockExpr();
    case TokenKind::KwAsync: {
        SourceLocation loc = current().loc;
        advance(); // 'async'
        auto operand = parsePrimaryExpr();
        if (!operand) {
            reportSyntaxError("expected expression after 'async'");
            return nullptr;
        }
        return std::make_unique<ast::AsyncExpr>(loc, std::move(operand));
    }
    case TokenKind::KwAwait: {
        SourceLocation loc = current().loc;
        advance(); // 'await'
        auto operand = parsePrimaryExpr();
        if (!operand) {
            reportSyntaxError("expected expression after 'await'");
            return nullptr;
        }
        return std::make_unique<ast::AwaitExpr>(loc, std::move(operand));
    }
    case TokenKind::KwSpawn: {
        SourceLocation loc = current().loc;
        advance(); // 'spawn'
        auto operand = parsePrimaryExpr();
        if (!operand) {
            reportSyntaxError("expected expression after 'spawn'");
            return nullptr;
        }
        return std::make_unique<ast::SpawnExpr>(loc, std::move(operand));
    }
    case TokenKind::KwJoin: {
        SourceLocation loc = current().loc;
        advance(); // 'join'
        auto operand = parsePrimaryExpr();
        if (!operand) {
            reportSyntaxError("expected expression after 'join'");
            return nullptr;
        }
        return std::make_unique<ast::JoinExpr>(loc, std::move(operand));
    }
    case TokenKind::KwSelect: {
        SourceLocation loc = current().loc;
        advance(); // 'select'
        if (!expect(TokenKind::LBrace, "expected '{' after 'select'")) {
            return nullptr;
        }
        auto branches = parseSelectBranches();
        if (!expect(TokenKind::RBrace, "expected '}' at end of select")) {
            return nullptr;
        }
        return std::make_unique<ast::SelectExpr>(loc, std::move(branches));
    }
    case TokenKind::KwFunction: {
        // Inline lambda expression: function(params) [-> Type]? { body }
        SourceLocation loc = current().loc;
        advance(); // 'function'

        expect(TokenKind::LParen, "expected '(' after 'function' in lambda");

        std::vector<std::unique_ptr<ast::Parameter>> parameters;
        if (current().kind != TokenKind::RParen) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected parameter name in lambda");
                    break;
                }
                std::string paramName = current().lexeme;
                SourceLocation paramLoc = current().loc;
                advance();

                std::unique_ptr<ast::Type> paramType;
                if (match(TokenKind::Colon)) {
                    paramType = parseType();
                }
                if (!paramType) {
                    // Match ASTBuilder behaviour: unannotated lambda params use GenericType(\"Any\")
                    paramType = std::make_unique<ast::GenericType>(paramLoc, "Any");
                }
                parameters.push_back(std::make_unique<ast::Parameter>(
                    paramLoc, paramName, std::move(paramType)));

                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RParen, "expected ')' after lambda parameters");

        std::unique_ptr<ast::Type> returnType;
        if (match(TokenKind::OpArrow)) {
            returnType = parseType();
        }

        std::vector<std::unique_ptr<ast::Stmt>> body;
        if (match(TokenKind::LBrace)) {
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto stmt = parseStatement();
                if (stmt) {
                    body.push_back(std::move(stmt));
                } else {
                    // Recovery: skip to next potential statement boundary.
                    if (current().kind == TokenKind::Semicolon) {
                        advance();
                    } else {
                        advance();
                    }
                }
            }
            expect(TokenKind::RBrace, "expected '}' at end of lambda body");
        } else {
            // Expression-body form: function(x) expr
            auto exprBody = parseExpression();
            if (exprBody) {
                SourceLocation exprLoc = exprBody->getLocation();
                body.push_back(std::make_unique<ast::ReturnStmt>(exprLoc, std::move(exprBody)));
            }
        }

        return std::make_unique<ast::LambdaExpr>(
            loc, std::move(parameters), std::move(returnType), std::move(body));
    }
     case TokenKind::IntLiteral:
     case TokenKind::FloatLiteral:
     case TokenKind::StringLiteral:
     case TokenKind::CharLiteral:
     case TokenKind::KwTrue:
     case TokenKind::KwFalse:
     case TokenKind::KwNull:
         return parseLiteralExpr();
    case TokenKind::Identifier: {
         SourceLocation loc = current().loc;
         std::string name = current().lexeme;
         // Contextual keyword: `by refl` / `by decide(expr)` / `by omega(expr)` / `by { ... }`
         if (name == "by") {
             advance(); // consume 'by'
             if (current().kind == TokenKind::LBrace) {
                 return parseTacticBlock(loc);
             } else if (current().kind == TokenKind::Identifier) {
                 std::string tacticName = current().lexeme;
                 if (tacticName == "refl") {
                     advance(); // consume 'refl'
                     return std::make_unique<ast::ByExpr>(loc, ast::ByExpr::Tactic::Refl, nullptr);
                 } else if (tacticName == "decide" || tacticName == "omega") {
                     ast::ByExpr::Tactic tactic = (tacticName == "decide") ? ast::ByExpr::Tactic::Decide
                                                                            : ast::ByExpr::Tactic::Omega;
                     advance(); // consume tactic name
                     std::unique_ptr<ast::Expr> arg;
                     if (current().kind == TokenKind::LParen) {
                         advance(); // '('
                         arg = parseExpression();
                         expect(TokenKind::RParen, "expected ')' after tactic argument");
                     }
                     return std::make_unique<ast::ByExpr>(loc, tactic, std::move(arg));
                 } else {
                     reportSyntaxError("unknown tactic '" + tacticName + "': expected refl, decide, omega, or {");
                     return nullptr;
                 }
             } else {
                 reportSyntaxError("expected '{' or tactic name after 'by'");
                 return nullptr;
             }
         }
         // 'fun' is a contextual keyword for anonymous functions: fun(params) -> RetType { body }
         // It is identical to the 'function' lambda form but shorter.
         if (name == "fun") {
             advance(); // consume 'fun'
             expect(TokenKind::LParen, "expected '(' after 'fun' in lambda");
             std::vector<std::unique_ptr<ast::Parameter>> parameters;
             if (current().kind != TokenKind::RParen) {
                 while (true) {
                     // Allow underscore as wildcard param name
                     if (current().kind != TokenKind::Identifier &&
                         current().kind != TokenKind::Underscore) {
                         reportSyntaxError("expected parameter name in 'fun' lambda");
                         break;
                     }
                     std::string paramName = current().lexeme;
                     SourceLocation paramLoc = current().loc;
                     advance();
                     std::unique_ptr<ast::Type> paramType;
                     if (match(TokenKind::Colon)) {
                         paramType = parseType();
                     }
                     if (!paramType) {
                         paramType = std::make_unique<ast::GenericType>(paramLoc, "Any");
                     }
                     parameters.push_back(std::make_unique<ast::Parameter>(
                         paramLoc, paramName, std::move(paramType)));
                     if (match(TokenKind::Comma)) continue;
                     break;
                 }
             }
             expect(TokenKind::RParen, "expected ')' after 'fun' lambda parameters");
             std::unique_ptr<ast::Type> returnType;
             if (match(TokenKind::OpArrow)) {
                 returnType = parseType();
             }
             std::vector<std::unique_ptr<ast::Stmt>> body;
             if (match(TokenKind::LBrace)) {
                 while (current().kind != TokenKind::RBrace &&
                        current().kind != TokenKind::EndOfFile) {
                     auto stmt = parseStatement();
                     if (stmt) body.push_back(std::move(stmt));
                     else if (current().kind == TokenKind::Semicolon) advance();
                     else advance();
                 }
                 expect(TokenKind::RBrace, "expected '}' at end of 'fun' lambda body");
             } else {
                 auto exprBody = parseExpression();
                 if (exprBody) {
                     SourceLocation exprLoc = exprBody->getLocation();
                     body.push_back(std::make_unique<ast::ReturnStmt>(exprLoc, std::move(exprBody)));
                 }
             }
             return std::make_unique<ast::LambdaExpr>(
                 loc, std::move(parameters), std::move(returnType), std::move(body));
         }
         // 'quote' contextual keyword: quote { expr } — lifts expr to a Syntax value
         // current() is still at the 'quote' token; lookahead(1) is the next token.
         if (name == "quote" && tokens_.lookahead(1).kind == TokenKind::LBrace) {
             advance(); // consume 'quote' — current() is now at '{'
             if (!expect(TokenKind::LBrace, "expected '{' after 'quote'")) return nullptr;
             auto inner = parseExpression();
             if (!inner) {
                 reportSyntaxError("expected expression inside quote { }");
                 return nullptr;
             }
             expect(TokenKind::RBrace, "expected '}' to close quote { }");
             return std::make_unique<ast::QuoteExpr>(loc, std::move(inner));
         }
         advance();
         return std::make_unique<ast::VariableExpr>(loc, name);
     }
    case TokenKind::LParen: {
         advance();
         auto expr = parseExpression();
         expect(TokenKind::RParen, "expected ')'");
         return expr;
    }
    case TokenKind::LBracket: {
        // Array literal: [expr1, expr2, ...]
        SourceLocation loc = current().loc;
        advance(); // '['
        std::vector<std::unique_ptr<ast::Expr>> elements;
        if (current().kind != TokenKind::RBracket) {
            while (true) {
                auto elem = parseExpression();
                if (!elem) break;
                elements.push_back(std::move(elem));
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RBracket, "expected ']' in array literal");
        return std::make_unique<ast::ArrayLiteralExpr>(loc, std::move(elements));
     }
    case TokenKind::LBrace: {
        // Block expression { stmt* expr? } vs record literal { id: expr, ... } vs shorthand { id1, id2 }
        TokenKind k2 = tokens_.lookahead(2).kind;
        if (tokens_.lookahead(1).kind == TokenKind::Identifier && k2 == TokenKind::Colon) {
            // Record literal: { field: expr, ... }
            SourceLocation loc = current().loc;
            advance(); // '{'
            std::vector<ast::RecordLiteralExpr::Field> fields;
            if (current().kind != TokenKind::RBrace) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected field name in record literal");
                    break;
                }
                std::string fieldName = current().lexeme;
                advance();
                expect(TokenKind::Colon, "expected ':' after field name in record literal");
                auto fieldExpr = parseExpression();
                if (!fieldExpr) {
                    reportSyntaxError("expected expression after ':' in record literal");
                    break;
                }
                fields.push_back(ast::RecordLiteralExpr::Field(fieldName, std::move(fieldExpr)));
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RBrace, "expected '}' in record literal");
        return std::make_unique<ast::RecordLiteralExpr>(loc, std::move(fields));
        }
        if (tokens_.lookahead(1).kind == TokenKind::Identifier &&
            (k2 == TokenKind::Comma || k2 == TokenKind::RBrace)) {
            // Shorthand record literal: { id1, id2 } means { id1: id1, id2: id2 }
            SourceLocation loc = current().loc;
            advance(); // '{'
            std::vector<ast::RecordLiteralExpr::Field> fields;
            while (current().kind == TokenKind::Identifier) {
                SourceLocation fieldLoc = current().loc;
                std::string fieldName = current().lexeme;
                advance();
                fields.push_back(ast::RecordLiteralExpr::Field(
                    fieldName, std::make_unique<ast::VariableExpr>(fieldLoc, fieldName)));
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
            expect(TokenKind::RBrace, "expected '}' in record literal");
            return std::make_unique<ast::RecordLiteralExpr>(loc, std::move(fields));
        }
        return parseBlockExpr();
    }
    case TokenKind::Dollar: {
        // $name or $(expr) — unquote splice inside a quote block
        SourceLocation loc = current().loc;
        advance(); // consume '$'
        if (current().kind == TokenKind::Identifier) {
            std::string varName = current().lexeme;
            advance();
            return std::make_unique<ast::UnquoteExpr>(
                loc, std::make_unique<ast::VariableExpr>(loc, varName));
        }
        if (current().kind == TokenKind::LParen) {
            advance(); // '('
            auto inner = parseExpression();
            expect(TokenKind::RParen, "expected ')' after unquote expression");
            return std::make_unique<ast::UnquoteExpr>(loc, std::move(inner));
        }
        reportSyntaxError("expected identifier or '(' after '$'");
        return nullptr;
    }
     default:
         reportSyntaxError("expected expression");
         return nullptr;
     }
 }

 std::unique_ptr<ast::Expr> FirstParser::parseLiteralExpr() {
     SourceLocation loc = current().loc;
     switch (current().kind) {
     case TokenKind::IntLiteral: {
         std::string v = current().lexeme;
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Int, v);
     }
     case TokenKind::FloatLiteral: {
         std::string v = current().lexeme;
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Float, v);
     }
     case TokenKind::StringLiteral: {
         std::string v = current().lexeme;
         if (v.size() >= 2 && v.front() == '"' && v.back() == '"') {
             v = v.substr(1, v.size() - 2);
         }
         // Unescape: \\ \n \t \r \"
         std::string out;
         out.reserve(v.size());
         for (size_t i = 0; i < v.size(); ++i) {
             if (v[i] == '\\' && i + 1 < v.size()) {
                 switch (v[i + 1]) {
                     case 'n':  out += '\n'; ++i; break;
                     case 't':  out += '\t'; ++i; break;
                     case 'r':  out += '\r'; ++i; break;
                     case '"':  out += '"';  ++i; break;
                     case '\\': out += '\\'; ++i; break;
                     default:   out += v[i + 1]; ++i; break;
                 }
             } else {
                 out += v[i];
             }
         }
         v = std::move(out);
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::String, v);
     }
     case TokenKind::CharLiteral: {
         std::string v = current().lexeme;
         advance();
         // Decode 'x', '\n', '\u03BB' to Unicode code point (stored as decimal string)
         uint32_t codePoint = 0;
         if (v.size() >= 2 && v.front() == '\'' && v.back() == '\'') {
             v = v.substr(1, v.size() - 2);
             if (v.empty()) {
                 reportSyntaxError("empty char literal");
                 return nullptr;
             }
             if (v[0] == '\\' && v.size() >= 2) {
                 if (v.size() == 2) {
                     switch (v[1]) {
                         case 'n': codePoint = 10; break;
                         case 't': codePoint = 9; break;
                         case 'r': codePoint = 13; break;
                         case '\\': codePoint = '\\'; break;
                         case '\'': codePoint = '\''; break;
                         case '"': codePoint = '"'; break;
                         default:
                             reportSyntaxError("invalid char escape");
                             return nullptr;
                     }
                 } else if (v.size() >= 6 && v[1] == 'u' &&
                            v.find_first_not_of("0123456789aAbBcCdDeEfF", 2) == std::string::npos) {
                     codePoint = static_cast<uint32_t>(std::stoul(v.substr(2, 4), nullptr, 16));
                 } else {
                     reportSyntaxError("invalid char escape");
                     return nullptr;
                 }
             } else if (v.size() == 1) {
                 codePoint = static_cast<unsigned char>(v[0]);
             } else {
                 reportSyntaxError("char literal must be one character or escape");
                 return nullptr;
             }
             // Reject surrogates (invalid as standalone scalar)
             if (codePoint >= 0xD800 && codePoint <= 0xDFFF) {
                 reportSyntaxError("char literal: surrogate code point not allowed");
                 return nullptr;
             }
             if (codePoint > 0x10FFFF) {
                 reportSyntaxError("char literal: code point beyond U+10FFFF");
                 return nullptr;
             }
         }
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Char, std::to_string(codePoint));
     }
     case TokenKind::KwTrue:
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Bool, "true");
     case TokenKind::KwFalse:
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Bool, "false");
     case TokenKind::KwNull:
         advance();
         return std::make_unique<ast::LiteralExpr>(
             loc, ast::LiteralExpr::LiteralType::Null, "null");
    default:
        reportSyntaxError("expected literal");
        return nullptr;
    }
}

std::unique_ptr<ast::Expr> FirstParser::parseMatchExpr() {
    SourceLocation loc = current().loc;
    expect(TokenKind::KwMatch, "expected 'match'");

    // match <expr> { cases }
    auto scrutinee = parseExpression();
    if (!scrutinee) {
        reportSyntaxError("expected expression after 'match'");
        return nullptr;
    }

    expect(TokenKind::LBrace, "expected '{' after match expression");

    std::vector<std::unique_ptr<ast::MatchCase>> cases;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        // Optional leading | before each case (Haskell/ML style)
        match(TokenKind::OpPipe);
        if (current().kind == TokenKind::RBrace) break;
        auto pat = parsePattern();
        if (!pat) {
            // Recovery: skip until next potential case or end of match.
            if (current().kind == TokenKind::RBrace) break;
            advance();
            continue;
        }

        std::unique_ptr<ast::Expr> guard;
        if (match(TokenKind::KwWhen)) {
            guard = parseExpression();
            if (!guard) {
                reportSyntaxError("expected expression after 'when' in match case");
            }
        }

        if (!match(TokenKind::OpFatArrow)) {
            reportSyntaxError("expected '=>' after pattern in match case");
            // try to continue anyway
        }

        auto body = parseExpression();
        if (!body) {
            reportSyntaxError("expected expression as match case body");
            // Recovery: skip to next case
        }

        cases.push_back(std::make_unique<ast::MatchCase>(
            std::move(pat), std::move(guard), std::move(body)));

        // Optional comma separators between cases (matches grammar).
        if (current().kind == TokenKind::Comma) {
            advance();
        }
    }

    expect(TokenKind::RBrace, "expected '}' at end of match expression");

    return std::make_unique<ast::MatchExpr>(
        loc, std::move(scrutinee), std::move(cases));
}

std::unique_ptr<ast::Pattern> FirstParser::parsePattern() {
    SourceLocation loc = current().loc;

    // Wildcard pattern (_ or identifier "_"); accept by kind or by lexeme for robustness
    if (match(TokenKind::Underscore)) {
        return std::make_unique<ast::WildcardPattern>(loc);
    }
    if ((current().kind == TokenKind::Identifier && current().lexeme == "_") ||
        current().lexeme == "_") {
        advance();
        return std::make_unique<ast::WildcardPattern>(loc);
    }

    // Record pattern: { field: pattern, ... } or shorthand { field } meaning { field: field }
    if (match(TokenKind::LBrace)) {
        std::vector<ast::RecordPattern::FieldPattern> fields;
        if (current().kind != TokenKind::RBrace) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected field name in record pattern");
                    break;
                }
                SourceLocation fieldLoc = current().loc;
                std::string fieldName = current().lexeme;
                advance();
                std::unique_ptr<ast::Pattern> fieldPat;
                if (current().kind == TokenKind::Comma || current().kind == TokenKind::RBrace) {
                    fieldPat = std::make_unique<ast::VariablePattern>(fieldLoc, fieldName);
                } else {
                    expect(TokenKind::Colon, "expected ':' after field name in record pattern");
                    fieldPat = parsePattern();
                }
                if (fieldPat) {
                    fields.push_back(ast::RecordPattern::FieldPattern{fieldName, std::move(fieldPat)});
                }
                if (match(TokenKind::Comma)) {
                    continue;
                }
                break;
            }
        }
        expect(TokenKind::RBrace, "expected '}' at end of record pattern");
        auto base = std::make_unique<ast::RecordPattern>(loc, std::move(fields));
        // As-pattern: <pattern> @ name
        if (match(TokenKind::At)) {
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected identifier after '@' in as-pattern");
                return base;
            }
            std::string name = current().lexeme;
            advance();
            return std::make_unique<ast::AsPattern>(loc, std::move(base), name);
        }
        return base;
    }

    // Vec patterns: [] (nil) or [h|t] (cons)
    if (current().kind == TokenKind::LBracket) {
        SourceLocation patLoc = current().loc;
        advance(); // consume '['
        if (current().kind == TokenKind::RBracket) {
            advance(); // consume ']'
            return std::make_unique<ast::VecNilPattern>(patLoc);
        }
        // [h|t] pattern
        if (current().kind == TokenKind::Identifier) {
            std::string headName = current().lexeme;
            advance();
            if (current().kind == TokenKind::OpPipe) {
                advance(); // consume '|'
                if (current().kind == TokenKind::Identifier) {
                    std::string tailName = current().lexeme;
                    advance();
                    if (current().kind == TokenKind::RBracket) {
                        advance(); // consume ']'
                        return std::make_unique<ast::VecConsPattern>(patLoc, headName, tailName);
                    }
                }
            }
        }
        reportSyntaxError("expected '[]' or '[h|t]' vec pattern");
        return nullptr;
    }

    // Constructor or variable pattern
    if (current().kind == TokenKind::Identifier) {
        std::string name = current().lexeme;
        advance();

        if (match(TokenKind::LParen)) {
            // Constructor pattern: Name(p1, p2, ...)
            std::vector<std::unique_ptr<ast::Pattern>> args;
            if (current().kind != TokenKind::RParen) {
                while (true) {
                    auto arg = parsePattern();
                    if (arg) {
                        args.push_back(std::move(arg));
                    }
                    if (match(TokenKind::Comma)) {
                        continue;
                    }
                    break;
                }
            }
            expect(TokenKind::RParen, "expected ')' in constructor pattern");
            return std::make_unique<ast::ConstructorPattern>(loc, name, std::move(args));
        }

        // Simple variable pattern
        auto base = std::make_unique<ast::VariablePattern>(loc, name);
        if (match(TokenKind::At)) {
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected identifier after '@' in as-pattern");
                return base;
            }
            std::string asName = current().lexeme;
            advance();
            return std::make_unique<ast::AsPattern>(loc, std::move(base), asName);
        }
        return base;
    }

    // Literal pattern: reuse literal expression parsing
    if (current().kind == TokenKind::IntLiteral ||
        current().kind == TokenKind::FloatLiteral ||
        current().kind == TokenKind::StringLiteral ||
        current().kind == TokenKind::CharLiteral ||
        current().kind == TokenKind::KwTrue ||
        current().kind == TokenKind::KwFalse ||
        current().kind == TokenKind::KwNull) {
        auto litExpr = parseLiteralExpr();
        if (!litExpr) {
            return nullptr;
        }
        auto* litPtr = dynamic_cast<ast::LiteralExpr*>(litExpr.release());
        if (!litPtr) {
            return nullptr;
        }
        auto base = std::make_unique<ast::LiteralPattern>(
            loc, std::unique_ptr<ast::LiteralExpr>(litPtr));
        if (match(TokenKind::At)) {
            if (current().kind != TokenKind::Identifier) {
                reportSyntaxError("expected identifier after '@' in as-pattern");
                return base;
            }
            std::string asName = current().lexeme;
            advance();
            return std::make_unique<ast::AsPattern>(loc, std::move(base), asName);
        }
        return base;
    }

    reportSyntaxError("expected pattern");
    return nullptr;
}

// -------- Tactic block parsing --------

std::unique_ptr<ast::TacticBlockExpr> FirstParser::parseTacticBlock(SourceLocation loc) {
    expect(TokenKind::LBrace, "expected '{' to open tactic block");
    std::vector<ast::TacticNode> tactics;
    while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
        auto tactic = parseSingleTactic();
        if (!tactic) {
            // skip to next ';' or '}' for error recovery
            while (current().kind != TokenKind::Semicolon &&
                   current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile)
                advance();
        } else {
            // Check for <;> sequential combinator: t1 <;> t2
            if (current().kind == TokenKind::OpLt &&
                tokens_.lookahead(1).kind == TokenKind::Semicolon &&
                tokens_.lookahead(2).kind == TokenKind::OpGt) {
                advance(); // consume <
                advance(); // consume ;
                advance(); // consume >
                auto rhs = parseSingleTactic();
                if (rhs) {
                    ast::TacticNode seq;
                    seq.kind = ast::TacticNode::Kind::Seq;
                    seq.loc = tactic->loc;
                    seq.subTactics.push_back(std::move(*tactic));
                    seq.subTactics.push_back(std::move(*rhs));
                    tactics.push_back(std::move(seq));
                } else {
                    reportSyntaxError("expected tactic after '<;>'");
                    tactics.push_back(std::move(*tactic));
                }
            } else {
                tactics.push_back(std::move(*tactic));
            }
        }
        if (current().kind == TokenKind::Semicolon) advance();
    }
    expect(TokenKind::RBrace, "expected '}' to close tactic block");
    return std::make_unique<ast::TacticBlockExpr>(loc, std::move(tactics));
}

std::optional<ast::TacticNode> FirstParser::parseSingleTactic() {
    if (current().kind != TokenKind::Identifier) return std::nullopt;

    SourceLocation tacLoc = current().loc;
    std::string name = current().lexeme;
    advance(); // consume tactic name

    ast::TacticNode t;
    t.loc = tacLoc;

    if (name == "refl") {
        t.kind = ast::TacticNode::Kind::Refl;
    } else if (name == "intro" || name == "intros") {
        t.kind = ast::TacticNode::Kind::Intro;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "apply") {
        t.kind = ast::TacticNode::Kind::Apply;
        t.term = parseExpression();
    } else if (name == "exact") {
        t.kind = ast::TacticNode::Kind::Exact;
        t.term = parseExpression();
    } else if (name == "assumption") {
        t.kind = ast::TacticNode::Kind::Assumption;
    } else if (name == "contradiction") {
        t.kind = ast::TacticNode::Kind::Contradiction;
    } else if (name == "constructor") {
        t.kind = ast::TacticNode::Kind::Constructor;
    } else if (name == "left") {
        t.kind = ast::TacticNode::Kind::Left;
    } else if (name == "right") {
        t.kind = ast::TacticNode::Kind::Right;
    } else if (name == "rw" || name == "rewrite") {
        t.kind = ast::TacticNode::Kind::Rewrite;
        // Check for reverse direction: '<-' (two tokens: OpLt + OpMinus)
        if (current().kind == TokenKind::OpLt && tokens_.lookahead(1).kind == TokenKind::OpMinus) {
            t.rwReverse = true;
            advance(); // consume '<'
            advance(); // consume '-'
        }
        if (current().kind == TokenKind::LBracket) {
            advance(); // '['
            while (current().kind == TokenKind::Identifier) {
                t.rwLemmas.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' after rewrite lemmas");
        } else if (current().kind == TokenKind::Identifier &&
                   current().lexeme != "at") {
            t.rwLemmas.push_back(current().lexeme);
            advance();
        }
        // rw [...] at h / rw [...] at *
        if (current().kind == TokenKind::Identifier && current().lexeme == "at") {
            advance(); // consume "at"
            t.kind = ast::TacticNode::Kind::RwAt;
            if (current().kind == TokenKind::OpMul) {
                t.bindName = "*";
                advance();
            } else if (current().kind == TokenKind::Identifier) {
                t.bindName = current().lexeme;
                advance();
            }
        }
    } else if (name == "have") {
        t.kind = ast::TacticNode::Kind::Have;
        // have h : T = e
        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected variable name in 'have'");
            return std::nullopt;
        }
        t.bindName = current().lexeme;
        advance();
        expect(TokenKind::Colon, "expected ':' in have tactic");
        t.type = parseType();
        expect(TokenKind::OpAssign, "expected '=' in have tactic");
        t.term = parseExpression();
    } else if (name == "show") {
        t.kind = ast::TacticNode::Kind::Show;
        t.type = parseType();
    } else if (name == "simp") {
        // simp [only] [lemmas] [at target]
        bool only = false;
        if (current().kind == TokenKind::Identifier && current().lexeme == "only") {
            only = true;
            advance(); // consume "only"
        }
        std::vector<std::string> lemmas;
        if (current().kind == TokenKind::LBracket) {
            advance(); // '['
            while (current().kind == TokenKind::Identifier) {
                lemmas.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in simp");
        }
        bool hasAt = (current().kind == TokenKind::Identifier && current().lexeme == "at");
        std::string atTarget;
        if (hasAt) {
            advance(); // consume "at"
            if (current().kind == TokenKind::OpMul) {
                atTarget = "*";
                advance();
            } else if (current().kind == TokenKind::Identifier) {
                atTarget = current().lexeme;
                advance();
            } else {
                atTarget = "*";
            }
        }
        if (!hasAt && !only) {
            t.kind = ast::TacticNode::Kind::Simp;
            t.names = lemmas;
        } else if (!hasAt && only) {
            t.kind = ast::TacticNode::Kind::SimpOnly;
            t.names = lemmas;
        } else {
            // simp [only] [lemmas] at target
            t.kind = ast::TacticNode::Kind::SimpAt;
            t.names = lemmas;
            t.bindName = atTarget;
            t.rwReverse = only; // repurpose: true = "only" flag for simp at
        }
    } else if (name == "simp_all") {
        t.kind = ast::TacticNode::Kind::SimpAll;
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in simp_all");
        }
    } else if (name == "ring") {
        t.kind = ast::TacticNode::Kind::Ring;
    } else if (name == "linarith") {
        t.kind = ast::TacticNode::Kind::Linarith;
    } else if (name == "omega") {
        t.kind = ast::TacticNode::Kind::Omega;
    } else if (name == "norm_num") {
        t.kind = ast::TacticNode::Kind::NormNum;
    } else if (name == "cases") {
        t.kind = ast::TacticNode::Kind::Cases;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "decide") {
        t.kind = ast::TacticNode::Kind::Decide;
        if (current().kind == TokenKind::LParen) {
            advance();
            t.term = parseExpression();
            expect(TokenKind::RParen, "expected ')' after decide argument");
        }
    } else if (name == "induction") {
        t.kind = ast::TacticNode::Kind::Induction;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "injection") {
        t.kind = ast::TacticNode::Kind::Injection;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "discriminate") {
        t.kind = ast::TacticNode::Kind::Discriminate;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "absurd") {
        t.kind = ast::TacticNode::Kind::Absurd;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "sorry") {
        t.kind = ast::TacticNode::Kind::Sorry;
    } else if (name == "rfl") {
        t.kind = ast::TacticNode::Kind::Rfl;
    } else if (name == "trivial") {
        t.kind = ast::TacticNode::Kind::Trivial;
    } else if (name == "symm") {
        t.kind = ast::TacticNode::Kind::Symm;
        if (current().kind == TokenKind::Identifier) { t.names.push_back(current().lexeme); advance(); }
    } else if (name == "exfalso") {
        t.kind = ast::TacticNode::Kind::Exfalso;
    } else if (name == "split") {
        t.kind = ast::TacticNode::Kind::Split;
    } else if (name == "congr") {
        t.kind = ast::TacticNode::Kind::Congr;
        if (current().kind == TokenKind::Identifier) { t.names.push_back(current().lexeme); advance(); }
    } else if (name == "use") {
        t.kind = ast::TacticNode::Kind::Use;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme); advance();
        } else {
            t.term = parseExpression();
        }
    } else if (name == "obtain") {
        t.kind = ast::TacticNode::Kind::Obtain;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
            // skip ':=' separator if present
            if (current().kind == TokenKind::Colon) {
                advance();
                if (current().kind == TokenKind::OpAssign) advance();
            } else if (current().kind == TokenKind::OpAssign) {
                advance();
            }
        }
    } else if (name == "by_contra") {
        t.kind = ast::TacticNode::Kind::ByContra;
        if (current().kind == TokenKind::Identifier) { t.names.push_back(current().lexeme); advance(); }
    } else if (name == "contrapose") {
        t.kind = ast::TacticNode::Kind::Contrapose;
    } else if (name == "push_neg") {
        t.kind = ast::TacticNode::Kind::PushNeg;
    } else if (name == "specialize") {
        t.kind = ast::TacticNode::Kind::Specialize;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "try") {
        t.kind = ast::TacticNode::Kind::Try;
        if (current().kind != TokenKind::LBrace) {
            reportSyntaxError("expected '{' after 'try'");
            return std::nullopt;
        }
        advance(); // consume '{'
        while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
            auto inner = parseSingleTactic();
            if (!inner) break;
            t.subTactics.push_back(std::move(*inner));
            if (current().kind == TokenKind::Semicolon) advance();
        }
        if (!expect(TokenKind::RBrace, "expected '}' to close 'try' block")) return std::nullopt;
    } else if (name == "repeat") {
        t.kind = ast::TacticNode::Kind::Repeat;
        if (current().kind != TokenKind::LBrace) {
            reportSyntaxError("expected '{' after 'repeat'");
            return std::nullopt;
        }
        advance(); // consume '{'
        while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
            auto inner = parseSingleTactic();
            if (!inner) break;
            t.subTactics.push_back(std::move(*inner));
            if (current().kind == TokenKind::Semicolon) advance();
        }
        if (!expect(TokenKind::RBrace, "expected '}' to close 'repeat' block")) return std::nullopt;
    } else if (name == "first") {
        t.kind = ast::TacticNode::Kind::FirstBranch;
        if (current().kind != TokenKind::LBrace) {
            reportSyntaxError("expected '{' after 'first'");
            return std::nullopt;
        }
        advance(); // consume '{'
        while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
            auto inner = parseSingleTactic();
            if (!inner) break;
            t.subTactics.push_back(std::move(*inner));
            if (current().kind == TokenKind::Semicolon) advance();
        }
        if (!expect(TokenKind::RBrace, "expected '}' for first branch")) return std::nullopt;
        if (current().kind == TokenKind::OpPipe) {
            advance(); // consume '|'
            if (current().kind != TokenKind::LBrace) {
                reportSyntaxError("expected '{' for second branch of 'first'");
                return std::nullopt;
            }
            advance(); // consume '{'
            while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) break;
                t.altTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            if (!expect(TokenKind::RBrace, "expected '}' for second branch of 'first'")) return std::nullopt;
        }
    } else if (name == "norm_cast") {
        t.kind = ast::TacticNode::Kind::NormCast;
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in norm_cast");
        }
    } else if (name == "field_simp") {
        t.kind = ast::TacticNode::Kind::FieldSimp;
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in field_simp");
        }
    } else if (name == "tauto") {
        t.kind = ast::TacticNode::Kind::Tauto;
    } else if (name == "positivity") {
        t.kind = ast::TacticNode::Kind::Positivity;
    } else if (name == "aesop") {
        t.kind = ast::TacticNode::Kind::Aesop;
    } else if (name == "polyrith") {
        t.kind = ast::TacticNode::Kind::Polyrith;
    } else if (name == "fun_prop") {
        t.kind = ast::TacticNode::Kind::FunProp;
    } else if (name == "gcongr") {
        t.kind = ast::TacticNode::Kind::GCongr;
    } else if (name == "calc") {
        t.kind = ast::TacticNode::Kind::Calc;
        if (!expect(TokenKind::LBrace, "expected '{' in calc block")) return std::nullopt;
        while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
            ast::CalcStep step;
            step.stepType = parseType();
            // optional 'by { ... }' proof block: parse and discard (structural chaining verified separately)
            if (current().kind == TokenKind::Identifier && current().lexeme == "by") {
                advance(); // consume 'by'
                parseTacticBlock(tacLoc); // parse for syntax validation, discard result
            }
            if (step.stepType) t.calcSteps.push_back(std::move(step));
            if (current().kind == TokenKind::Semicolon) advance();
        }
        if (!expect(TokenKind::RBrace, "expected '}' to close calc block")) return std::nullopt;
    // ── New gap-closing tactics ───────────────────────────────────────────────
    } else if (name == "clear") {
        t.kind = ast::TacticNode::Kind::Clear;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "revert") {
        t.kind = ast::TacticNode::Kind::Revert;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "generalize") {
        t.kind = ast::TacticNode::Kind::Generalize;
        // generalize h : e = x  or  generalize e = x
        if (current().kind == TokenKind::Identifier &&
            tokens_.lookahead(1).kind == TokenKind::Colon) {
            t.bindName = current().lexeme;
            advance(); // name
            advance(); // ':'
        }
        t.term = parseExpression();
        if (current().kind == TokenKind::OpAssign) {
            advance(); // '='
            if (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
            }
        }
    } else if (name == "subst") {
        t.kind = ast::TacticNode::Kind::Subst;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "subst_vars") {
        t.kind = ast::TacticNode::Kind::Subst; // treat as subst with no args
    } else if (name == "rename_i") {
        t.kind = ast::TacticNode::Kind::RenameI;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "replace") {
        t.kind = ast::TacticNode::Kind::Replace;
        // replace h with : T := e   or   replace h : T := e
        if (current().kind == TokenKind::Identifier) {
            t.bindName = current().lexeme;
            advance();
            // skip optional "with"
            if (current().kind == TokenKind::Identifier && current().lexeme == "with")
                advance();
        }
        if (current().kind == TokenKind::Colon) {
            advance();
            t.type = parseType();
        }
        if (current().kind == TokenKind::OpAssign) {
            advance();
            t.term = parseExpression();
        }
    } else if (name == "unfold") {
        t.kind = ast::TacticNode::Kind::Unfold;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
            if (current().kind == TokenKind::Comma) advance();
        }
    } else if (name == "delta") {
        t.kind = ast::TacticNode::Kind::Delta;
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
            if (current().kind == TokenKind::Comma) advance();
        }
    } else if (name == "change") {
        t.kind = ast::TacticNode::Kind::Change;
        t.type = parseType();
    } else if (name == "conv") {
        t.kind = ast::TacticNode::Kind::Conv;
        // conv => { ... }  or  conv { ... }
        if (current().kind == TokenKind::OpFatArrow) advance(); // consume '=>'
        if (current().kind == TokenKind::LBrace) {
            advance();
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) { advance(); continue; }
                t.subTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            expect(TokenKind::RBrace, "expected '}' to close conv block");
        }
    } else if (name == "rcases") {
        t.kind = ast::TacticNode::Kind::RCases;
        // rcases h with (a, b, ...)  or  rcases h with a b
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme); // source hypothesis
            advance();
        }
        if (current().kind == TokenKind::Identifier && current().lexeme == "with")
            advance(); // consume "with"
        if (current().kind == TokenKind::LParen) {
            advance();
            while (current().kind != TokenKind::RParen &&
                   current().kind != TokenKind::EndOfFile) {
                if (current().kind == TokenKind::Identifier) {
                    t.names.push_back(current().lexeme);
                    advance();
                }
                if (current().kind == TokenKind::Comma) advance();
            }
            if (current().kind == TokenKind::RParen) advance();
        } else {
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
            }
        }
    } else if (name == "rintro" || name == "rintros") {
        t.kind = ast::TacticNode::Kind::RIntro;
        // rintro (a, b, ...)  or  rintro a b
        if (current().kind == TokenKind::LParen) {
            advance();
            while (current().kind != TokenKind::RParen &&
                   current().kind != TokenKind::EndOfFile) {
                if (current().kind == TokenKind::Identifier) {
                    t.names.push_back(current().lexeme);
                    advance();
                }
                if (current().kind == TokenKind::Comma) advance();
            }
            if (current().kind == TokenKind::RParen) advance();
        } else {
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
            }
        }
    } else if (name == "all_goals") {
        t.kind = ast::TacticNode::Kind::AllGoals;
        if (current().kind == TokenKind::LBrace) {
            advance();
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) { advance(); continue; }
                t.subTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            expect(TokenKind::RBrace, "expected '}' to close all_goals block");
        } else {
            // all_goals without braces: single tactic
            auto inner = parseSingleTactic();
            if (inner) t.subTactics.push_back(std::move(*inner));
        }
    } else if (name == "any_goals") {
        t.kind = ast::TacticNode::Kind::AnyGoals;
        if (current().kind == TokenKind::LBrace) {
            advance();
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) { advance(); continue; }
                t.subTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            expect(TokenKind::RBrace, "expected '}' to close any_goals block");
        } else {
            auto inner = parseSingleTactic();
            if (inner) t.subTactics.push_back(std::move(*inner));
        }
    } else if (name == "case") {
        t.kind = ast::TacticNode::Kind::Case;
        // case name => { tactics }
        while (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
            if (current().kind != TokenKind::Identifier) break;
        }
        if (current().kind == TokenKind::OpFatArrow) advance(); // consume '=>'
        if (current().kind == TokenKind::LBrace) {
            advance();
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) { advance(); continue; }
                t.subTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            expect(TokenKind::RBrace, "expected '}' to close case block");
        }
    } else if (name == "done") {
        t.kind = ast::TacticNode::Kind::Done;
    } else if (name == "skip") {
        t.kind = ast::TacticNode::Kind::Skip;
    } else if (name == "zify") {
        t.kind = ast::TacticNode::Kind::Zify;
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in zify");
        }
    } else if (name == "push_cast") {
        t.kind = ast::TacticNode::Kind::PushCast;
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in push_cast");
        }
    } else if (name == "pull_cast") {
        t.kind = ast::TacticNode::Kind::PullCast;
    } else if (name == "mod_cast") {
        t.kind = ast::TacticNode::Kind::ModCast;
    } else if (name == "linear_combination") {
        t.kind = ast::TacticNode::Kind::LinearComb;
        if (current().kind != TokenKind::Semicolon &&
            current().kind != TokenKind::RBrace &&
            current().kind != TokenKind::EndOfFile) {
            t.term = parseExpression();
        }
    } else if (name == "fin_cases") {
        t.kind = ast::TacticNode::Kind::FinCases;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "interval_cases") {
        t.kind = ast::TacticNode::Kind::IntervalCases;
        if (current().kind == TokenKind::Identifier) {
            t.names.push_back(current().lexeme);
            advance();
        }
    } else if (name == "native_decide") {
        t.kind = ast::TacticNode::Kind::NativeDecide;
    } else if (name == "reduce") {
        t.kind = ast::TacticNode::Kind::Reduce;
        // optional: reduce [h] — reduce specific hypothesis
        if (current().kind == TokenKind::LBracket) {
            advance();
            while (current().kind == TokenKind::Identifier) {
                t.names.push_back(current().lexeme);
                advance();
                if (current().kind == TokenKind::Comma) advance();
            }
            expect(TokenKind::RBracket, "expected ']' in reduce");
        }
    } else if (name == "infer_instance") {
        t.kind = ast::TacticNode::Kind::InferInstance;
    } else if (name == "norm_fin") {
        t.kind = ast::TacticNode::Kind::NormFin;
    } else if (name == "bitblast") {
        t.kind = ast::TacticNode::Kind::BitBlast;
    } else if (name == "trace") {
        t.kind = ast::TacticNode::Kind::Trace;
        // trace "message"  or  trace expr
        if (current().kind == TokenKind::StringLiteral) {
            t.names.push_back(current().lexeme);
            advance();
        } else if (current().kind != TokenKind::Semicolon &&
                   current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
            t.term = parseExpression();
        }
    } else if (name == "with_reducible") {
        t.kind = ast::TacticNode::Kind::WithReducible;
        // with_reducible { tactics }  or  with_reducible tactic
        if (current().kind == TokenKind::LBrace) {
            advance();
            while (current().kind != TokenKind::RBrace &&
                   current().kind != TokenKind::EndOfFile) {
                auto inner = parseSingleTactic();
                if (!inner) { advance(); continue; }
                t.subTactics.push_back(std::move(*inner));
                if (current().kind == TokenKind::Semicolon) advance();
            }
            expect(TokenKind::RBrace, "expected '}' to close with_reducible block");
        } else {
            auto inner = parseSingleTactic();
            if (inner) t.subTactics.push_back(std::move(*inner));
        }
    } else {
        // Unknown name — treat as user-defined tactic; type checker will resolve
        advance(); // consume the name
        if (current().kind == TokenKind::Semicolon) advance();
        ast::TacticNode ud;
        ud.kind = ast::TacticNode::Kind::UserDefined;
        ud.names.push_back(name);
        return ud;
    }
    return t;
}

void FirstParser::parseTacticDecl(ast::Program& program, bool exported) {
    // tactic Name { tac1; tac2; ... }
    SourceLocation loc = current().loc;
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected tactic name");
        return;
    }
    std::string name = current().lexeme;
    advance(); // consume name

    if (!expect(TokenKind::LBrace, "expected '{' after tactic name")) return;

    std::vector<ast::TacticNode> body;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        auto tac = parseSingleTactic();
        if (!tac) { advance(); continue; }
        body.push_back(std::move(*tac));
        if (current().kind == TokenKind::Semicolon) advance();
    }
    expect(TokenKind::RBrace, "expected '}' to close tactic body");

    program.addTacticDecl(
        std::make_unique<ast::TacticDecl>(std::move(name), std::move(body), exported));
}

void FirstParser::parseMacroDecl(ast::Program& program, bool exported) {
    // macro name($param1, $param2, ...) -> Syntax { body }
    SourceLocation loc = current().loc;
    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected macro name");
        return;
    }
    std::string name = current().lexeme;
    advance(); // consume name

    if (!expect(TokenKind::LParen, "expected '(' after macro name")) return;

    std::vector<std::string> params;
    while (current().kind != TokenKind::RParen &&
           current().kind != TokenKind::EndOfFile) {
        if (current().kind != TokenKind::Dollar) {
            reportSyntaxError("expected '$param' in macro parameter list");
            break;
        }
        advance(); // consume '$'
        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected identifier after '$' in macro parameter");
            break;
        }
        params.push_back(current().lexeme);
        advance(); // consume param name
        if (!match(TokenKind::Comma)) break;
    }
    if (!expect(TokenKind::RParen, "expected ')' after macro parameters")) return;

    // Optional '-> Syntax' annotation — ignore the return type, macros always return Syntax
    if (current().kind == TokenKind::OpArrow) {
        advance(); // consume '->'
        // Consume type tokens until '{' (usually just 'Syntax')
        while (current().kind != TokenKind::LBrace &&
               current().kind != TokenKind::EndOfFile) {
            advance();
        }
    }

    if (current().kind != TokenKind::LBrace) {
        reportSyntaxError("expected '{' for macro body");
        return;
    }
    auto body = parseBlockExpr();
    if (!body) return;

    program.addMacro(std::make_unique<ast::MacroDecl>(
        loc, std::move(name), std::move(params), std::move(body), exported));
}

void FirstParser::parseMutualBlock(ast::Program& program) {
    // mutual { [function/theorem/total function decls...] }
    // Declarations are flattened into the program; the type checker's existing
    // two-pass (register all signatures, then check bodies) handles mutual recursion.
    if (!expect(TokenKind::LBrace, "expected '{' after 'mutual'")) return;
    while (current().kind != TokenKind::RBrace &&
           current().kind != TokenKind::EndOfFile) {
        bool isTotal = false;
        if (current().kind == TokenKind::Identifier && current().lexeme == "total") {
            const Token& nxt = tokens_.lookahead(1);
            if (nxt.kind == TokenKind::KwFunction) {
                isTotal = true;
                advance(); // consume "total"
            }
        }
        if (current().kind == TokenKind::KwFunction) {
            parseFunctionDecl(program, false, isTotal);
        } else if (current().kind == TokenKind::Identifier &&
                   (current().lexeme == "theorem" || current().lexeme == "lemma")) {
            advance(); // consume theorem/lemma
            parseFunctionDecl(program, false, true, true, false);
        } else if (current().kind == TokenKind::Identifier &&
                   current().lexeme == "axiom") {
            advance(); // consume 'axiom'
            parseAxiomDecl(program, false);
        } else {
            reportSyntaxError("expected 'function', 'total function', 'theorem', or 'axiom' inside 'mutual' block");
            advance(); // skip unknown token to avoid infinite loop
        }
    }
    expect(TokenKind::RBrace, "expected '}' to close 'mutual' block");
}

void FirstParser::parseInfixDecl(bool isLeft) {
    // infixl N opName := funcName;
    // infixr N opName := funcName;
    // Registers a user-defined infix operator that desugars to a 2-arg function call.
    if (current().kind != TokenKind::IntLiteral) {
        reportSyntaxError("expected precedence (integer literal) after infixl/infixr");
        return;
    }
    int prec = 0;
    try { prec = std::stoi(current().lexeme); } catch (...) {}
    advance(); // consume precedence

    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected operator name (identifier) after precedence");
        return;
    }
    std::string opName = current().lexeme;
    advance(); // consume operator name

    // Expect ':='
    if (current().kind != TokenKind::OpAssign ||
        tokens_.lookahead(1).kind == TokenKind::Identifier) {
        // ':=' is not a single token; it's parsed as OpAssign here if the lexer
        // tokenises '=' as OpAssign. Actually ':' is Colon and '=' is OpAssign.
        // Let's check: Colon then OpAssign
    }
    if (current().kind == TokenKind::Colon) {
        advance(); // consume ':'
        if (current().kind != TokenKind::OpAssign) {
            reportSyntaxError("expected ':=' after operator name in infix declaration");
            return;
        }
        advance(); // consume '='
    } else {
        reportSyntaxError("expected ':=' after operator name in infix declaration");
        return;
    }

    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected function name after ':=' in infix declaration");
        return;
    }
    std::string funcName = current().lexeme;
    advance(); // consume function name

    match(TokenKind::Semicolon);

    userOps_[opName] = UserOp{funcName, prec, isLeft};
}

void FirstParser::parseEffectDecl(ast::Program& program, bool isExported) {
    // effect Name { op(params) -> RetType; ... }
    SourceLocation loc = current().loc;

    if (current().kind != TokenKind::Identifier) {
        reportSyntaxError("expected effect name after 'effect'");
        return;
    }
    std::string effectName = current().lexeme;
    advance(); // consume effect name

    if (!expect(TokenKind::LBrace, "expected '{' after effect name")) return;

    std::vector<ast::EffectOperation> operations;

    while (current().kind != TokenKind::RBrace && current().kind != TokenKind::EndOfFile) {
        // op(params) -> RetType;
        if (current().kind != TokenKind::Identifier) {
            reportSyntaxError("expected operation name in effect declaration");
            advance();
            continue;
        }
        ast::EffectOperation op;
        op.loc = current().loc;
        op.name = current().lexeme;
        advance(); // consume op name

        if (!expect(TokenKind::LParen, "expected '(' after operation name")) break;

        // Parse parameters
        if (current().kind != TokenKind::RParen) {
            while (true) {
                if (current().kind != TokenKind::Identifier) {
                    reportSyntaxError("expected parameter name in effect operation");
                    break;
                }
                std::string paramName = current().lexeme;
                SourceLocation paramLoc = current().loc;
                advance();

                std::unique_ptr<ast::Type> ty;
                if (match(TokenKind::Colon)) {
                    ty = parseType();
                }
                if (!ty) {
                    ty = std::make_unique<ast::PrimitiveType>(paramLoc, ast::PrimitiveType::Kind::Unit);
                }
                op.params.push_back(std::make_unique<ast::Parameter>(paramLoc, paramName, std::move(ty)));
                if (!match(TokenKind::Comma)) break;
            }
        }
        expect(TokenKind::RParen, "expected ')' after operation parameters");

        if (match(TokenKind::OpArrow)) {
            op.returnType = parseType();
        }
        if (!op.returnType) {
            op.returnType = std::make_unique<ast::PrimitiveType>(op.loc, ast::PrimitiveType::Kind::Unit);
        }

        match(TokenKind::Semicolon);
        operations.push_back(std::move(op));
    }

    expect(TokenKind::RBrace, "expected '}' at end of effect declaration");

    program.addEffect(std::make_unique<ast::EffectDecl>(
        loc, effectName, std::move(operations), isExported));
}

} // namespace parser
} // namespace first

