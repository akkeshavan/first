#pragma once

#include "first/ast/node.h"
#include "first/ast/types.h"
#include "first/ast/visitor.h"
#include <string>
#include <vector>
#include <memory>

namespace first {
namespace ast {

// Forward declarations
class Pattern;
class MatchCase;
class Parameter;
class Stmt;

// Base class for expressions
class Expr : public ASTNode {
public:
    Expr(const SourceLocation& location) : ASTNode(location) {}
};

// Literal expression node
class LiteralExpr : public Expr {
public:
    enum class LiteralType {
        Int,
        Float,
        Bool,
        String,
        Char,
        Null
    };

    LiteralExpr(const SourceLocation& location, LiteralType type, const std::string& value)
        : Expr(location), type_(type), value_(value) {}

    LiteralType getType() const { return type_; }
    const std::string& getValue() const { return value_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitLiteralExpr(this);
    }
    
    std::string getNodeType() const override { return "LiteralExpr"; }

private:
    LiteralType type_;
    std::string value_;
};

// Binary operator expression
class BinaryExpr : public Expr {
public:
    enum class Op {
        Add, Sub, Mul, Div, Mod,
        Eq, Ne, Lt, Le, Gt, Ge,
        And, Or
    };

    BinaryExpr(const SourceLocation& location, Op op, 
               std::unique_ptr<Expr> left, std::unique_ptr<Expr> right)
        : Expr(location), op_(op), left_(std::move(left)), right_(std::move(right)) {}

    Op getOp() const { return op_; }
    Expr* getLeft() const { return left_.get(); }
    Expr* getRight() const { return right_.get(); }

    // When set by type checker: use this function for ==/!= (Eq) or for </<=/>/>= (Ord) instead of built-in
    const std::string& getEqFunctionName() const { return eqFunctionName_; }
    void setEqFunctionName(std::string name) { eqFunctionName_ = std::move(name); }
    const std::string& getCompareFunctionName() const { return compareFunctionName_; }
    void setCompareFunctionName(std::string name) { compareFunctionName_ = std::move(name); }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitBinaryExpr(this);
    }
    
    std::string getNodeType() const override { return "BinaryExpr"; }

private:
    Op op_;
    std::unique_ptr<Expr> left_;
    std::unique_ptr<Expr> right_;
    std::string eqFunctionName_;       // non-empty => use this for == and !=
    std::string compareFunctionName_; // non-empty => use this for <, <=, >, >=
};

// Unary operator expression
class UnaryExpr : public Expr {
public:
    enum class Op {
        Neg,    // Unary minus
        Not     // Logical not
    };

    UnaryExpr(const SourceLocation& location, Op op, std::unique_ptr<Expr> operand)
        : Expr(location), op_(op), operand_(std::move(operand)) {}

    Op getOp() const { return op_; }
    Expr* getOperand() const { return operand_.get(); }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitUnaryExpr(this);
    }
    
    std::string getNodeType() const override { return "UnaryExpr"; }

private:
    Op op_;
    std::unique_ptr<Expr> operand_;
};

// Variable reference expression
class VariableExpr : public Expr {
public:
    VariableExpr(const SourceLocation& location, const std::string& name)
        : Expr(location), name_(name) {}

    const std::string& getName() const { return name_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitVariableExpr(this);
    }
    
    std::string getNodeType() const override { return "VariableExpr"; }

private:
    std::string name_;
};

// Function call expression
class FunctionCallExpr : public Expr {
public:
    FunctionCallExpr(const SourceLocation& location, const std::string& name,
                     std::vector<std::unique_ptr<Expr>> args)
        : Expr(location), name_(name), args_(std::move(args)) {}

    const std::string& getName() const { return name_; }
    const std::vector<std::unique_ptr<Expr>>& getArgs() const { return args_; }

    /** Inferred type arguments for generic calls (set by type checker). Empty if not a generic call. */
    const std::vector<std::unique_ptr<Type>>& getInferredTypeArgs() const { return inferredTypeArgs_; }
    void setInferredTypeArgs(std::vector<std::unique_ptr<Type>> args) {
        inferredTypeArgs_ = std::move(args);
    }
    bool hasInferredTypeArgs() const { return !inferredTypeArgs_.empty(); }

    /** True when this call was produced by desugaring >>=, >>, <$>, <*> (parser sets this). */
    bool isDesugaredMonadicOp() const { return isDesugaredMonadicOp_; }
    void setDesugaredMonadicOp(bool b) { isDesugaredMonadicOp_ = b; }

    /** Resolved instance method function name (mangled). Set by type checker for class method dispatch. */
    const std::string& getResolvedFunctionName() const { return resolvedFunctionName_; }
    void setResolvedFunctionName(std::string name) { resolvedFunctionName_ = std::move(name); }
    bool hasResolvedFunctionName() const { return !resolvedFunctionName_.empty(); }

    void prependArg(std::unique_ptr<Expr> arg) {
        args_.insert(args_.begin(), std::move(arg));
    }

    void accept(ASTVisitor& visitor) override {
        visitor.visitFunctionCallExpr(this);
    }

    std::string getNodeType() const override { return "FunctionCallExpr"; }

private:
    std::string name_;
    std::vector<std::unique_ptr<Expr>> args_;
    std::vector<std::unique_ptr<Type>> inferredTypeArgs_;
    bool isDesugaredMonadicOp_ = false;
    std::string resolvedFunctionName_;
};

// Constructor call expression (for ADT constructors)
class ConstructorExpr : public Expr {
public:
    ConstructorExpr(const SourceLocation& location,
                    const std::string& constructorName,
                    std::vector<std::unique_ptr<Expr>> arguments)
        : Expr(location), constructorName_(constructorName), arguments_(std::move(arguments)) {}
    
    const std::string& getConstructorName() const { return constructorName_; }
    const std::vector<std::unique_ptr<Expr>>& getArguments() const { return arguments_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitConstructorExpr(this);
    }
    
    std::string getNodeType() const override { return "ConstructorExpr"; }

private:
    std::string constructorName_;
    std::vector<std::unique_ptr<Expr>> arguments_;
};

// Match expression (pattern matching)
class MatchExpr : public Expr {
public:
    MatchExpr(const SourceLocation& location,
              std::unique_ptr<Expr> matchedExpr,
              std::vector<std::unique_ptr<MatchCase>> cases);
    
    Expr* getMatchedExpr() const;
    const std::vector<std::unique_ptr<MatchCase>>& getCases() const;
    // Set by type checker for IR: concrete scrutinee type (e.g. Option<Int>) so payload types can be resolved
    Type* getScrutineeType() const { return scrutineeType_.get(); }
    void setScrutineeType(std::unique_ptr<Type> t) { scrutineeType_ = std::move(t); }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitMatchExpr(this);
    }
    
    std::string getNodeType() const override { return "MatchExpr"; }

private:
    std::unique_ptr<Expr> matchedExpr_;
    std::vector<std::unique_ptr<MatchCase>> cases_;
    std::unique_ptr<Type> scrutineeType_;
};

// Range expression: start..end (step 1) or start, second..end (step = second - first). Haskell-style.
// .. = exclusive end, ..= = inclusive end.
class RangeExpr : public Expr {
public:
    RangeExpr(const SourceLocation& location,
              std::unique_ptr<Expr> start,
              std::unique_ptr<Expr> end,
              bool inclusive,
              std::unique_ptr<Expr> stepHint = nullptr)
        : Expr(location), start_(std::move(start)), end_(std::move(end)), inclusive_(inclusive),
          stepHint_(std::move(stepHint)) {}

    Expr* getStart() const { return start_.get(); }
    Expr* getEnd() const { return end_.get(); }
    bool isInclusive() const { return inclusive_; }
    /// If set, step = stepHint - start (Haskell first, second..last). Otherwise step = 1.
    Expr* getStepHint() const { return stepHint_.get(); }
    bool hasStepHint() const { return stepHint_ != nullptr; }

    void accept(ASTVisitor& visitor) override {
        visitor.visitRangeExpr(this);
    }
    std::string getNodeType() const override { return "RangeExpr"; }

private:
    std::unique_ptr<Expr> start_;
    std::unique_ptr<Expr> end_;
    bool inclusive_;
    std::unique_ptr<Expr> stepHint_;
};

// Array literal expression: [expr1, expr2, ...]
class ArrayLiteralExpr : public Expr {
public:
    ArrayLiteralExpr(const SourceLocation& location,
                     std::vector<std::unique_ptr<Expr>> elements)
        : Expr(location), elements_(std::move(elements)) {}

    const std::vector<std::unique_ptr<Expr>>& getElements() const { return elements_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitArrayLiteralExpr(this);
    }
    
    std::string getNodeType() const override { return "ArrayLiteralExpr"; }

private:
    std::vector<std::unique_ptr<Expr>> elements_;
};

// Array indexing expression: arr[index]
class ArrayIndexExpr : public Expr {
public:
    ArrayIndexExpr(const SourceLocation& location,
                   std::unique_ptr<Expr> array,
                   std::unique_ptr<Expr> index)
        : Expr(location), array_(std::move(array)), index_(std::move(index)) {}

    Expr* getArray() const { return array_.get(); }
    Expr* getIndex() const { return index_.get(); }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitArrayIndexExpr(this);
    }
    
    std::string getNodeType() const override { return "ArrayIndexExpr"; }

private:
    std::unique_ptr<Expr> array_;
    std::unique_ptr<Expr> index_;
};

// Record literal expression: {field1: value1, field2: value2}
class RecordLiteralExpr : public Expr {
public:
    struct Field {
        std::string name;
        std::unique_ptr<Expr> value;
        
        Field(const std::string& n, std::unique_ptr<Expr> v)
            : name(n), value(std::move(v)) {}
    };

    RecordLiteralExpr(const SourceLocation& location,
                      std::vector<Field> fields)
        : Expr(location), fields_(std::move(fields)) {}

    const std::vector<Field>& getFields() const { return fields_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitRecordLiteralExpr(this);
    }
    
    std::string getNodeType() const override { return "RecordLiteralExpr"; }

private:
    std::vector<Field> fields_;
};

// Field access expression: record.field
class FieldAccessExpr : public Expr {
public:
    FieldAccessExpr(const SourceLocation& location,
                    std::unique_ptr<Expr> record,
                    const std::string& fieldName)
        : Expr(location), record_(std::move(record)), fieldName_(fieldName) {}

    Expr* getRecord() const { return record_.get(); }
    const std::string& getFieldName() const { return fieldName_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitFieldAccessExpr(this);
    }
    
    std::string getNodeType() const override { return "FieldAccessExpr"; }

private:
    std::unique_ptr<Expr> record_;
    std::string fieldName_;
};

// Method call expression (interface only): receiver.methodName(args) -> methodName(receiver, args...)
class MethodCallExpr : public Expr {
public:
    MethodCallExpr(const SourceLocation& location,
                  std::unique_ptr<Expr> receiver,
                  const std::string& methodName,
                  std::vector<std::unique_ptr<Expr>> args)
        : Expr(location), receiver_(std::move(receiver)), methodName_(methodName), args_(std::move(args)) {}

    Expr* getReceiver() const { return receiver_.get(); }
    const std::string& getMethodName() const { return methodName_; }
    const std::vector<std::unique_ptr<Expr>>& getArgs() const { return args_; }

    /** Inferred type of receiver (set by type checker) for IR dispatch. */
    const std::vector<std::unique_ptr<Type>>& getInferredTypeArgs() const { return inferredTypeArgs_; }
    void setInferredTypeArgs(std::vector<std::unique_ptr<Type>> args) {
        inferredTypeArgs_ = std::move(args);
    }
    bool hasInferredTypeArgs() const { return !inferredTypeArgs_.empty(); }

    /** Resolved implementation function name (e.g. "optionMap" for map on Option). Set by type checker; IR uses this for dispatch. */
    const std::string& getImplFunctionName() const { return implFunctionName_; }
    void setImplFunctionName(std::string name) { implFunctionName_ = std::move(name); }
    bool hasImplFunctionName() const { return !implFunctionName_.empty(); }

    void accept(ASTVisitor& visitor) override {
        visitor.visitMethodCallExpr(this);
    }

    std::string getNodeType() const override { return "MethodCallExpr"; }

private:
    std::unique_ptr<Expr> receiver_;
    std::string methodName_;
    std::vector<std::unique_ptr<Expr>> args_;
    std::vector<std::unique_ptr<Type>> inferredTypeArgs_;
    std::string implFunctionName_;
};

// Lambda expression (closure): (params) => body or function(params) body
// Forward declarations for Parameter and Stmt are in the forward declarations section
class LambdaExpr : public Expr {
public:
    LambdaExpr(const SourceLocation& location,
               std::vector<std::unique_ptr<Parameter>> parameters,
               std::unique_ptr<Type> returnType,
               std::vector<std::unique_ptr<Stmt>> body);
    
    const std::vector<std::unique_ptr<Parameter>>& getParameters() const { return parameters_; }
    Type* getReturnType() const { return returnType_.get(); }
    void setReturnType(std::unique_ptr<Type> t) { returnType_ = std::move(t); }
    const std::vector<std::unique_ptr<Stmt>>& getBody() const { return body_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitLambdaExpr(this);
    }
    
    std::string getNodeType() const override { return "LambdaExpr"; }

private:
    std::vector<std::unique_ptr<Parameter>> parameters_;
    std::unique_ptr<Type> returnType_;
    std::vector<std::unique_ptr<Stmt>> body_;
};

// Concurrency: async expr (returns Promise<T,E>), await expr (unwraps Promise)
class AsyncExpr : public Expr {
public:
    AsyncExpr(const SourceLocation& location, std::unique_ptr<Expr> operand)
        : Expr(location), operand_(std::move(operand)) {}

    Expr* getOperand() const { return operand_.get(); }
    void accept(ASTVisitor& visitor) override { visitor.visitAsyncExpr(this); }
    std::string getNodeType() const override { return "AsyncExpr"; }
private:
    std::unique_ptr<Expr> operand_;
};

class AwaitExpr : public Expr {
public:
    AwaitExpr(const SourceLocation& location, std::unique_ptr<Expr> operand)
        : Expr(location), operand_(std::move(operand)) {}

    Expr* getOperand() const { return operand_.get(); }
    void accept(ASTVisitor& visitor) override { visitor.visitAwaitExpr(this); }
    std::string getNodeType() const override { return "AwaitExpr"; }
private:
    std::unique_ptr<Expr> operand_;
};

// spawn expr (returns Task<T>), join expr (unwraps Task)
class SpawnExpr : public Expr {
public:
    SpawnExpr(const SourceLocation& location, std::unique_ptr<Expr> operand)
        : Expr(location), operand_(std::move(operand)) {}

    Expr* getOperand() const { return operand_.get(); }
    void accept(ASTVisitor& visitor) override { visitor.visitSpawnExpr(this); }
    std::string getNodeType() const override { return "SpawnExpr"; }
private:
    std::unique_ptr<Expr> operand_;
};

class JoinExpr : public Expr {
public:
    JoinExpr(const SourceLocation& location, std::unique_ptr<Expr> operand)
        : Expr(location), operand_(std::move(operand)) {}

    Expr* getOperand() const { return operand_.get(); }
    void accept(ASTVisitor& visitor) override { visitor.visitJoinExpr(this); }
    std::string getNodeType() const override { return "JoinExpr"; }
private:
    std::unique_ptr<Expr> operand_;
};

// Select branch: receive (<- channel => x: stmt) | send (channel <- value: stmt) | else: stmt
class SelectBranch {
public:
    enum class Kind { Receive, Send, Else };
    SelectBranch(SourceLocation location, Kind kind,
                 std::unique_ptr<Expr> channelExpr,
                 std::string varName,
                 std::unique_ptr<Expr> valueExpr,
                 std::unique_ptr<Stmt> statement);
    ~SelectBranch();  // Defined in select_branch.cpp (needs complete Stmt type)
    const SourceLocation& getLocation() const { return location_; }
    Kind getKind() const { return kind_; }
    Expr* getChannelExpr() const { return channelExpr_.get(); }
    const std::string& getVarName() const { return varName_; }
    Expr* getValueExpr() const { return valueExpr_.get(); }
    Stmt* getStatement() const { return statement_.get(); }
private:
    SourceLocation location_;
    Kind kind_;
    std::unique_ptr<Expr> channelExpr_;
    std::string varName_;
    std::unique_ptr<Expr> valueExpr_;
    std::unique_ptr<Stmt> statement_;
};

// Select expression: select { branches }
class SelectExpr : public Expr {
public:
    SelectExpr(const SourceLocation& location,
               std::vector<std::unique_ptr<SelectBranch>> branches)
        : Expr(location), branches_(std::move(branches)) {}
    const std::vector<std::unique_ptr<SelectBranch>>& getBranches() const { return branches_; }
    void accept(ASTVisitor& visitor) override { visitor.visitSelectExpr(this); }
    std::string getNodeType() const override { return "SelectExpr"; }
private:
    std::vector<std::unique_ptr<SelectBranch>> branches_;
};

// If expression (Rust-style): if (cond) thenBranch else elseBranch — value is branch value
// elseBranch can be another IfExpr (else if) or BlockExpr or any Expr
class IfExpr : public Expr {
public:
    IfExpr(const SourceLocation& location,
           std::unique_ptr<Expr> condition,
           std::unique_ptr<Expr> thenBranch,
           std::unique_ptr<Expr> elseBranch)
        : Expr(location), condition_(std::move(condition)),
          thenBranch_(std::move(thenBranch)), elseBranch_(std::move(elseBranch)) {}

    Expr* getCondition() const { return condition_.get(); }
    Expr* getThenBranch() const { return thenBranch_.get(); }
    Expr* getElseBranch() const { return elseBranch_.get(); }

    void accept(ASTVisitor& visitor) override { visitor.visitIfExpr(this); }
    std::string getNodeType() const override { return "IfExpr"; }
private:
    std::unique_ptr<Expr> condition_;
    std::unique_ptr<Expr> thenBranch_;
    std::unique_ptr<Expr> elseBranch_;
};

// Propagate expression: `expr?` — unwraps Ok(v) to v, or early-returns Err(e)
// Valid inside any function/interaction whose return type is Result<_, E>.
class PropagateExpr : public Expr {
public:
    PropagateExpr(const SourceLocation& location, std::unique_ptr<Expr> operand)
        : Expr(location), operand_(std::move(operand)) {}
    Expr* getOperand() const { return operand_.get(); }
    // Type annotations set by the type checker
    void setOkType(std::unique_ptr<Type> t) { okType_ = std::move(t); }
    void setErrType(std::unique_ptr<Type> t) { errType_ = std::move(t); }
    Type* getOkType() const { return okType_.get(); }
    Type* getErrType() const { return errType_.get(); }
    void accept(ASTVisitor& visitor) override { visitor.visitPropagateExpr(this); }
    std::string getNodeType() const override { return "PropagateExpr"; }
private:
    std::unique_ptr<Expr> operand_;
    std::unique_ptr<Type> okType_;
    std::unique_ptr<Type> errType_;
};

// ByExpr: proof term — `by refl`, `by decide(expr)`, `by omega(expr)`
// Type is Bool at runtime (emits i64 1); type checker verifies the proof obligation.
class ByExpr : public Expr {
public:
    enum class Tactic { Refl, Decide, Omega };
    ByExpr(const SourceLocation& loc, Tactic tactic, std::unique_ptr<Expr> arg)
        : Expr(loc), tactic_(tactic), arg_(std::move(arg)) {}
    Tactic getTactic() const { return tactic_; }
    Expr* getArg() const { return arg_.get(); }
    std::string getNodeType() const override { return "ByExpr"; }
    void accept(ASTVisitor& visitor) override { visitor.visitByExpr(this); }
private:
    Tactic tactic_;
    std::unique_ptr<Expr> arg_;
};

// CalcStep: one step in a calc block (proves an equality by transitivity).
// The proof tactics are parsed for syntax validation but not stored here;
// chaining is verified structurally in the type checker.
struct CalcStep {
    std::unique_ptr<Type> stepType;
    CalcStep() = default;
    CalcStep(CalcStep&&) = default;
    CalcStep& operator=(CalcStep&&) = default;
};

// TacticNode: a single tactic in a by { ... } block.
struct TacticNode {
    enum class Kind {
        Refl, Intro, Apply, Exact, Assumption, Contradiction,
        Constructor, Left, Right, Rewrite, Have, Show,
        Simp, Ring, Linarith, Omega, NormNum, Cases, Decide,
        Induction,    // induction x — structural induction on ADT variable
        Injection,    // injection h — constructor injectivity: Ctor(a)=Ctor(b) → a=b
        Discriminate, // discriminate h — distinct constructors derive False
        Absurd,       // absurd h1 h2 — h1: P and h2: ¬P → close any goal
        Sorry,        // sorry — close any goal with a warning (placeholder proof)
        Rfl,          // rfl — alias for refl
        Trivial,      // trivial — try refl, assumption, decide in sequence
        Symm,         // symm — reverse Eq goal: Eq(a,b) → Eq(b,a); or symm h
        Exfalso,      // exfalso — change goal to False
        Split,        // split — alias for constructor on And/product goals
        Congr,        // congr — from Eq(f a, f b), reduce to Eq(a, b)
        // Tier 5
        Calc,         // calc { Eq(a,b) by {...}; Eq(b,c) by {...}; } — transitivity chain
        Use,          // use e — provide witness for Exists/Sigma goal
        Obtain,       // obtain a b := h — destructure And/Exists hypothesis
        ByContra,     // by_contra h — proof by contradiction: add ¬goal, change goal to False
        Contrapose,   // contrapose — transform P→Q goal to ¬Q→¬P
        PushNeg,      // push_neg — eliminate double negation ¬¬P → P
        Specialize,   // specialize h arg — instantiate universal hypothesis h with argument
        // Tier 1 Lean4 gap-closing
        Try,          // try { tac; } — always succeeds; runs body, ignores failures
        Repeat,       // repeat { tac; } — repeats body until no goal consumed
        FirstBranch,  // first { t1; } | { t2; } — tries first branch, falls back to second
        NormCast,     // norm_cast — normalize type coercions (Nat→Int→Real)
        FieldSimp,    // field_simp — clear denominators in field expressions
        Tauto,        // tauto — propositional tautology solver
        // Tier 2 Lean4 gap-closing
        Positivity,   // positivity — prove expr ≥ 0 or expr > 0
        Aesop,        // aesop — combined proof search (refl/decide/ring/omega/simp/assumption)
        // Immediate wins
        Seq,          // t1 <;> t2 — apply t1, then apply t2 to all remaining goals
        // Lean 4 gap-closing (polyrith/fun_prop/gcongr)
        Polyrith,     // polyrith — polynomial arithmetic via Groebner basis oracle
        FunProp,      // fun_prop — function property oracle (continuity, measurability, etc.)
        GCongr,       // gcongr — generalized congruence oracle
        UserDefined,  // user-defined tactic: names[0] = tactic name, resolved at type-check time
        // Hypothesis management
        Clear,        // clear h — remove hypothesis from context
        Revert,       // revert x — move hypothesis/variable back into goal
        Generalize,   // generalize h : e = x — replace expression with fresh variable
        Subst,        // subst h — substitute variable equality from hypothesis
        RenameI,      // rename_i x — rename auto-generated inaccessible hypothesis
        Replace,      // replace h with : T := e — replace hypothesis with new type
        // Rewriting control
        RwAt,         // rw [h] at hyp / rw [h] at * — rewrite inside a hypothesis
        SimpOnly,     // simp only [h1, h2] — simp restricted to explicit lemma list
        SimpAt,       // simp at h / simp at * — simp targeting specific hypothesis
        SimpAll,      // simp_all — simp goal + all hypotheses simultaneously
        Unfold,       // unfold f — unfold definition of f in the goal
        Delta,        // delta f — delta reduction (unfold by definition)
        Change,       // change T — change goal to definitionally equal type T
        Conv,         // conv => { ... } — focused rewriting inside a subterm
        // Pattern matching
        RCases,       // rcases h with (a, b) — deep nested pattern matching on hypothesis
        RIntro,       // rintro (a, b) — intro with immediate destructuring
        // Goal management
        AllGoals,     // all_goals { t } — apply tactic to every open goal
        AnyGoals,     // any_goals { t } — apply tactic to any goal that accepts it
        Case,         // case name => { t } — select a named subgoal by name
        Done,         // done — assert all goals are closed (error if any remain)
        Skip,         // skip — no-op tactic (useful in combinators)
        // Numeric / cast tactics
        Zify,         // zify — convert Nat goals to Int
        PushCast,     // push_cast — push coercions inward
        PullCast,     // pull_cast — pull coercions outward
        ModCast,      // mod_cast — simplify goals with modular casts
        LinearComb,   // linear_combination e — close with explicit linear combination certificate
        FinCases,     // fin_cases x — enumerate all cases of a Fin n variable
        IntervalCases,// interval_cases x — case-split over a ≤ x ≤ b
        NativeDecide, // native_decide — decide via native compiled code (fast path)
        // P3 remaining
        Reduce,       // reduce — normalize goal by beta/delta/iota reduction
        InferInstance,// infer_instance — close a typeclass/instance goal by synthesis
        NormFin,      // norm_fin — normalize Fin n arithmetic in the goal
        BitBlast,     // bitblast — bit-vector decision procedure
        Trace,        // trace "msg" — emit debug message, leave goal unchanged
        WithReducible // with_reducible { t } — run t with reducible transparency setting
    };
    Kind kind = Kind::Refl;
    SourceLocation loc;
    std::vector<std::string> names;         // intro names; simp lemma names; cases var; obtain/specialize args
    std::unique_ptr<Expr> term;             // apply/exact/have value / decide arg
    std::unique_ptr<Type> type;             // have type / show type
    std::string bindName;                   // have bind name ("h" in "have h : T = e")
    std::vector<std::string> rwLemmas;      // rewrite/rw lemma list
    bool rwReverse = false;                 // true when rw ← (reverse direction)
    std::vector<CalcStep> calcSteps;        // steps in a calc block
    std::vector<TacticNode> subTactics;     // try/repeat body; first left branch
    std::vector<TacticNode> altTactics;     // first right branch
    TacticNode() = default;
    TacticNode(TacticNode&&) = default;
    TacticNode& operator=(TacticNode&&) = default;
};

// TacticBlockExpr: `by { tac1; tac2; ... }`
// Proof-irrelevant at runtime: always emits i64 1.
class TacticBlockExpr : public Expr {
public:
    TacticBlockExpr(const SourceLocation& loc, std::vector<TacticNode> tactics)
        : Expr(loc), tactics_(std::move(tactics)) {}
    const std::vector<TacticNode>& getTactics() const { return tactics_; }
    std::string getNodeType() const override { return "TacticBlockExpr"; }
    void accept(ASTVisitor& visitor) override { visitor.visitTacticBlockExpr(this); }
private:
    std::vector<TacticNode> tactics_;
};

// quote { expr } — lifts an expression to a Syntax value at compile time (macro).
class QuoteExpr : public Expr {
public:
    QuoteExpr(const SourceLocation& loc, std::unique_ptr<Expr> quoted)
        : Expr(loc), quoted_(std::move(quoted)) {}
    Expr* getQuoted() const { return quoted_.get(); }
    std::unique_ptr<Expr> takeQuoted() { return std::move(quoted_); }
    void accept(ASTVisitor& visitor) override { (void)visitor; }
    std::string getNodeType() const override { return "QuoteExpr"; }
private:
    std::unique_ptr<Expr> quoted_;
};

// $name or $(expr) inside a quote — splices a Syntax value back into the quote.
class UnquoteExpr : public Expr {
public:
    UnquoteExpr(const SourceLocation& loc, std::unique_ptr<Expr> inner)
        : Expr(loc), inner_(std::move(inner)) {}
    Expr* getInner() const { return inner_.get(); }
    void accept(ASTVisitor& visitor) override { (void)visitor; }
    std::string getNodeType() const override { return "UnquoteExpr"; }
private:
    std::unique_ptr<Expr> inner_;
};

} // namespace ast
} // namespace first
