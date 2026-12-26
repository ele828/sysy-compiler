#pragma once

#include "ast/ast.h"
#include "ast/ast_recursive_visitor.h"
#include "core/global_context.h"
#include "ir/basic_block.h"
#include "ir/instruction.h"
#include "ir/ir_builder.h"
#include "ir/module.h"

namespace sysy {

class IREmitter final : public AstRecursiveVisitor<IREmitter> {
  using Base = AstRecursiveVisitor<IREmitter>;

 public:
  IREmitter(GlobalContext& ctx, Module& module);

  void Emit(CompilationUnit* unit);

 private:
  AllocaInst* CreateTempAlloca(Type* type, std::string_view name);

  Constant* EvaluateConstantExpression(Expression* expr);

  void VisitFunctionDeclaration(FunctionDeclaration* fun_decl);

  void VisitConstantDeclaration(ConstantDeclaration* const_decl);

  void VisitVariableDeclaration(VariableDeclaration* var_decl);

  void VisitExpressionStatement(ExpressionStatement* expr_stmt);

  void VisitReturnStatement(ReturnStatement* return_stmt);

  Constant* EmitInitializer(Type* type, Expression* expr);

  Constant* EmitInitList(ArrayType* array_type,
                         InitListExpression* init_list_expr);

  Value* EmitExpression(Expression* expr);

  Constant* EmitIntegerLiteral(IntegerLiteral* int_lit);

  Constant* EmitFloatingLiteral(FloatingLiteral* float_lit);

  Instruction* EmitBinaryOperation(BinaryOperation* bin_op);

  Instruction* EmitLogicalAndExpr(Type* result_type, Expression* lhs,
                                  Expression* rhs);

  Instruction* EmitLogicalOrExpr(Type* result_type, Expression* lhs,
                                 Expression* rhs);

  void EmitBlock(BasicBlock* basic_block, bool is_finished = false);

  void EmitBranch(BasicBlock* target);

  void EmitBranchOnBoolExpr(Expression* cond, BasicBlock* true_block,
                            BasicBlock* false_block);

  Value* EvaluateExprAsBool(Expression* expr);

  Value* EmitConversionToBool(Value* value);

  Value* EmitIntToBoolConversion(Value* value);

  Argument* EmitFunctionParameter(ParameterDeclaration* param);

  Value* EmitDeclarationReference(DeclarationReference* expr);

  Value* EmitImplicitCast(ImplicitCastExpression* expr);

  Value* ResolveDeclrationReference(DeclarationReference* decl_ref);

  class FunctionScope {
   public:
    explicit FunctionScope(IREmitter& ir_emitter) : ir_emitter_(ir_emitter) {}

    ~FunctionScope() {
      ir_emitter_.function_ = nullptr;
      ir_emitter_.entry_ = nullptr;
      ir_emitter_.alloca_insert_point_ = nullptr;
      ir_emitter_.local_decl_map_.clear();
    }

   private:
    IREmitter& ir_emitter_;
  };

  GlobalContext& ctx_;
  Module& module_;
  IRBuilder builder_;

  // Function related data are managed by FunctionScope
  Function* function_{};
  BasicBlock* entry_{};
  Instruction::InsertPoint alloca_insert_point_{};
  std::unordered_map<Declaration*, Value*> local_decl_map_;

  friend Base;
  friend FunctionScope;
};

}  // namespace sysy
