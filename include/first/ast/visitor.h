#pragma once

// Forward declarations
namespace first {
namespace ast {
    class ASTNode;
    class LiteralExpr;
    class BinaryExpr;
    class UnaryExpr;
    class VariableExpr;
    class FunctionCallExpr;
    class RangeExpr;
    class ArrayLiteralExpr;
    class ArrayIndexExpr;
    class RecordLiteralExpr;
    class FieldAccessExpr;
    class MethodCallExpr;
    class ConstructorExpr;
    class MatchExpr;
    class LambdaExpr;
    class AsyncExpr;
    class AwaitExpr;
    class SpawnExpr;
    class JoinExpr;
    class SelectExpr;
    class BlockExpr;
    class IfExpr;
    class PropagateExpr;
    class ByExpr;
    class TacticBlockExpr;
    class VariableDecl;
    class ReturnStmt;
    class ExprStmt;
    class IfStmt;
    class AssignmentStmt;
    class ForInStmt;
    class SelectStmt;
    class LoopStmt;
    class BreakStmt;
    class FunctionDecl;
    class InteractionDecl;
    class EffectDecl;
    class TypeDecl;
    class InterfaceDecl;
    class ImplementationDecl;
    class ImportDecl;
    class Program;
}
}

namespace first {
namespace ast {

// Visitor interface for AST traversal
class ASTVisitor {
public:
    virtual ~ASTVisitor() = default;
    
    // Expression nodes
    virtual void visitLiteralExpr(LiteralExpr* node) {}
    virtual void visitBinaryExpr(BinaryExpr* node) {}
    virtual void visitUnaryExpr(UnaryExpr* node) {}
    virtual void visitVariableExpr(VariableExpr* node) {}
    virtual void visitFunctionCallExpr(FunctionCallExpr* node) {}
    virtual void visitRangeExpr(RangeExpr* node) {}
    virtual void visitArrayLiteralExpr(ArrayLiteralExpr* node) {}
    virtual void visitArrayIndexExpr(ArrayIndexExpr* node) {}
    virtual void visitRecordLiteralExpr(RecordLiteralExpr* node) {}
    virtual void visitFieldAccessExpr(FieldAccessExpr* node) {}
    virtual void visitMethodCallExpr(MethodCallExpr* node) {}
    virtual void visitConstructorExpr(ConstructorExpr* node) {}
    virtual void visitMatchExpr(MatchExpr* node) {}
    virtual void visitLambdaExpr(LambdaExpr* node) {}
    virtual void visitAsyncExpr(AsyncExpr* node) {}
    virtual void visitAwaitExpr(AwaitExpr* node) {}
    virtual void visitSpawnExpr(SpawnExpr* node) {}
    virtual void visitJoinExpr(JoinExpr* node) {}
    virtual void visitSelectExpr(SelectExpr* node) {}
    virtual void visitBlockExpr(BlockExpr* node) {}
    virtual void visitIfExpr(IfExpr* node) {}
    virtual void visitPropagateExpr(PropagateExpr* node) {}
    virtual void visitByExpr(ByExpr* node) {}
    virtual void visitTacticBlockExpr(TacticBlockExpr* node) { (void)node; }

    // Vec pattern nodes
    virtual void visitVecNilPattern(class VecNilPattern* node) {}
    virtual void visitVecConsPattern(class VecConsPattern* node) {}

    // Universe type node
    virtual void visitUniverseType(class UniverseType* node) {}

    // Prop sort node
    virtual void visitPropType(class PropType* node) {}

    // Propositional equality type: Eq(lhs, rhs)
    virtual void visitEqType(class EqType* node) {}

    // Statement nodes
    virtual void visitSigmaDestructStmt(class SigmaDestructStmt* node) { (void)node; }
    virtual void visitVariableDecl(VariableDecl* node) {}
    virtual void visitReturnStmt(ReturnStmt* node) {}
    virtual void visitExprStmt(ExprStmt* node) {}
    virtual void visitIfStmt(IfStmt* node) {}
    virtual void visitAssignmentStmt(AssignmentStmt* node) {}
    virtual void visitForInStmt(ForInStmt* node) {}
    virtual void visitSelectStmt(SelectStmt* node) {}
    virtual void visitLoopStmt(LoopStmt* node) {}
    virtual void visitBreakStmt(BreakStmt* node) {}
    
    // Declaration nodes
    virtual void visitFunctionDecl(FunctionDecl* node) {}
    virtual void visitInteractionDecl(InteractionDecl* node) {}
    virtual void visitEffectDecl(EffectDecl* node) { (void)node; }
    virtual void visitTypeDecl(TypeDecl* node) {}
    virtual void visitInterfaceDecl(InterfaceDecl* node) {}
    virtual void visitImplementationDecl(ImplementationDecl* node) {}
    virtual void visitImportDecl(ImportDecl* node) {}
    
    // Top-level nodes
    virtual void visitProgram(Program* node) {}
};

} // namespace ast
} // namespace first
