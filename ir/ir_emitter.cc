#include "ir/ir_emitter.h"

#include "ast/ast.h"
#include "base/logging.h"
#include "base/type_casts.h"
#include "core/evaluator.h"
#include "core/type.h"
#include "ir/basic_block.h"
#include "ir/cfg.h"
#include "ir/constant.h"
#include "ir/constants.h"
#include "ir/function.h"
#include "ir/global_variable.h"
#include "ir/instruction.h"
#include "ir/ir_builder.h"

namespace sysy {

IREmitter::IREmitter(GlobalContext& ctx, Module& module)
    : ctx_(ctx), module_(module), builder_(ctx) {}

void IREmitter::Emit(CompilationUnit* unit) {
  for (auto& decl : unit->body()) {
    if (auto* const_decl = DynamicTo<ConstantDeclaration>(decl)) {
      auto* gv = GlobalVariable::Create(module_, const_decl->type(), true,
                                        const_decl->name());
      Constant* initializer =
          EmitInitializer(const_decl->type(), const_decl->init_value());
      gv->set_initializer(initializer);
    } else if (auto* var_decl = DynamicTo<VariableDeclaration>(decl)) {
      auto* gv = GlobalVariable::Create(module_, var_decl->type(), false,
                                        var_decl->name());
      Constant* initializer =
          EmitInitializer(var_decl->type(), var_decl->init_value());
      gv->set_initializer(initializer);
    } else if (auto* fun_decl = DynamicTo<FunctionDeclaration>(decl)) {
      VisitFunctionDeclaration(fun_decl);
    } else {
      NOTREACHED();
    }
  }
}

AllocaInst* IREmitter::CreateTempAlloca(Type* type, std::string_view name) {
  DCHECK(entry_);

  auto* alloca = new AllocaInst(type);
  if (alloca_insert_point_ == entry_->inst_list().end()) {
    alloca->InsertInto(entry_);
  } else {
    alloca->InsertAfter(alloca_insert_point_);
  }
  alloca->SetName(name);
  ++alloca_insert_point_;
  return alloca;
}

Constant* IREmitter::EvaluateConstantExpression(Expression* expr) {
  if (!expr) {
    return nullptr;
  }

  auto result = Evaluator().Evaluate(expr);
  if (!result.has_value()) {
    return nullptr;
  }

  if (result.is_int()) {
    return ConstantInt::Get(ctx_, result.has_value() ? result.get<int>() : 0);
  }

  return ConstantFP::Get(ctx_, result.has_value() ? result.get<float>() : 0.f);
}

void IREmitter::VisitFunctionDeclaration(FunctionDeclaration* fun_decl) {
  auto* function = Function::Create(To<FunctionType>(fun_decl->type()),
                                    fun_decl->name(), module_);
  for (size_t i = 0; i < fun_decl->parameters().size(); ++i) {
    auto& param = fun_decl->parameters()[i];
    function->argument(i)->SetName(param->name());
  }

  FunctionScope function_scope(*this);

  function_ = function;
  entry_ = BasicBlock::Create(ctx_, "entry", *function);
  function_->basic_blocks().Append(entry_);

  builder_.SetInsertPoint(entry_);
  alloca_insert_point_ = entry_->inst_list().end();

  Visit(fun_decl->body());

  auto* function_type = To<FunctionType>(function->type());
  if (function_type->return_type() == Type::GetVoidType(ctx_)) {
    // TODO(eric): add return inst if current block doest not have terminator.
  }
}

void IREmitter::VisitConstantDeclaration(ConstantDeclaration* const_decl) {
  auto* alloca = CreateTempAlloca(const_decl->type(), const_decl->name());
  local_decl_map_.emplace(const_decl, alloca);

  auto* init_value = const_decl->init_value();
  if (!init_value) {
    return;
  }

  auto* constant = EvaluateConstantExpression(init_value);
  DCHECK(constant);
  builder_.CreateStore(constant, alloca);
}

void IREmitter::VisitVariableDeclaration(VariableDeclaration* var_decl) {
  auto* alloca = CreateTempAlloca(var_decl->type(), var_decl->name());
  local_decl_map_.emplace(var_decl, alloca);

  auto* init_value = var_decl->init_value();
  if (!init_value) {
    return;
  }

  auto* constant = EvaluateConstantExpression(init_value);
  if (constant) {
    builder_.CreateStore(constant, alloca);
    return;
  }

  auto* value = EmitExpression(init_value);
  builder_.CreateStore(value, alloca);
}

void IREmitter::VisitExpressionStatement(ExpressionStatement* expr_stmt) {
  if (auto* expr = expr_stmt->expression()) {
    EmitExpression(expr);
  }
}

Constant* IREmitter::EmitInitializer(Type* type, Expression* expr) {
  if (auto* array_type = DynamicTo<ArrayType>(type)) {
    return EmitInitList(array_type, To<InitListExpression>(expr));
  }

  auto* constant = EvaluateConstantExpression(expr);
  DCHECK(constant);

  return constant;
}

Constant* IREmitter::EmitInitList(ArrayType* array_type,
                                  InitListExpression* init_list_expr) {
  if (!init_list_expr) {
    return ConstantArray::Get(array_type, {});
  }

  Type* element_type = array_type->element_type();

  std::vector<Constant*> elements;
  size_t element_count = init_list_expr->list().size();
  elements.reserve(element_count);
  for (auto& expr : init_list_expr->list()) {
    elements.push_back(EmitInitializer(expr->type(), expr));
  }

  if (init_list_expr->array_filler()) {
    auto* constant_array_type = DynamicTo<ConstantArrayType>(array_type);
    DCHECK(constant_array_type);

    for (size_t i = 0; i < constant_array_type->size() - element_count; ++i) {
      if (Type::IsInt(element_type)) {
        auto* filler = ConstantInt::Get(ctx_, 0);
        elements.push_back(filler);
      } else if (Type::IsFloat(element_type)) {
        auto* filler = ConstantFP::Get(ctx_, 0.f);
        elements.push_back(filler);
      } else if (auto* element_array_type =
                     DynamicTo<ArrayType>(element_type)) {
        auto* filler = ConstantArray::Get(element_array_type, {});
        elements.push_back(filler);
      }
    }
  }

  return ConstantArray::Get(array_type, elements);
}

Value* IREmitter::EmitExpression(Expression* expr) {
  switch (expr->kind()) {
    case AstNode::Kind::kIntegerLiteral:
      return EmitIntegerLiteral(To<IntegerLiteral>(expr));
    case AstNode::Kind::kFloatingLiteral:
      return EmitFloatingLiteral(To<FloatingLiteral>(expr));
    case AstNode::Kind::kUnaryOperation: {
      return {};
    }
    case AstNode::Kind::kBinaryOperation:
      return EmitBinaryOperation(To<BinaryOperation>(expr));
    case AstNode::Kind::kDeclarationReference: {
      return EmitDeclarationReference(To<DeclarationReference>(expr));
    }
    case AstNode::Kind::kInitList: {
      return {};
    }
    case AstNode::Kind::kArraySubscript: {
      return {};
    }
    case AstNode::Kind::kCallExpression: {
      return {};
    }
    case AstNode::Kind::kImplicitCast: {
      return EmitImplicitCast(To<ImplicitCastExpression>(expr));
    }
    case AstNode::Kind::kImplicitValueInit: {
      return {};
    }
    default:
      NOTREACHED();
  }

  return {};
}

Constant* IREmitter::EmitIntegerLiteral(IntegerLiteral* int_lit) {
  return ConstantInt::Get(ctx_, int_lit->value());
}

Constant* IREmitter::EmitFloatingLiteral(FloatingLiteral* float_lit) {
  return ConstantFP::Get(ctx_, float_lit->value());
}

Instruction* IREmitter::EmitBinaryOperation(BinaryOperation* bin_op) {
  DCHECK(bin_op->lhs()->type() == bin_op->rhs()->type());

  if (bin_op->op() == BinaryOperator::kAssign) {
    Value* lhs =
        ResolveDeclrationReference(To<DeclarationReference>(bin_op->lhs()));
    Value* rhs = EmitExpression(bin_op->rhs());
    return builder_.CreateStore(rhs, lhs);
  }

  if (bin_op->op() == BinaryOperator::kLAnd) {
    return EmitLogicalAndExpr(bin_op->type(), bin_op->lhs(), bin_op->rhs());
  }

  if (bin_op->op() == BinaryOperator::kLOr) {
    return EmitLogicalOrExpr(bin_op->type(), bin_op->lhs(), bin_op->rhs());
  }

  Instruction* result{};
  bool is_float_op = Type::IsFloat(bin_op->lhs()->type());

  Value* lhs = EmitExpression(bin_op->lhs());
  Value* rhs = EmitExpression(bin_op->rhs());

  switch (bin_op->op()) {
    case BinaryOperator::kInvalid:
      NOTREACHED();
    case BinaryOperator::kAdd:
      if (!is_float_op) {
        result = builder_.CreateAdd(lhs, rhs, "add");
      } else {
        result = builder_.CreateFAdd(lhs, rhs, "add");
      }
      break;
    case BinaryOperator::kSub:
      if (!is_float_op) {
        result = builder_.CreateSub(lhs, rhs, "sub");
      } else {
        result = builder_.CreateFSub(lhs, rhs, "sub");
      }
      break;
    case BinaryOperator::kMul:
      if (!is_float_op) {
        result = builder_.CreateMul(lhs, rhs, "mul");
      } else {
        result = builder_.CreateFMul(lhs, rhs, "mul");
      }
      break;
    case BinaryOperator::kDiv:
      if (!is_float_op) {
        result = builder_.CreateDiv(lhs, rhs, "div");
      } else {
        result = builder_.CreateFDiv(lhs, rhs, "div");
      }
      break;
    case BinaryOperator::kRem:
      if (!is_float_op) {
        result = builder_.CreateRem(lhs, rhs, "rem");
      } else {
        // Not supported.
        NOTREACHED();
      }
      break;
    case BinaryOperator::kLt:
      if (!is_float_op) {
        result = builder_.CreateICmpSLt(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpOLt(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kGt:
      if (!is_float_op) {
        result = builder_.CreateICmpSGt(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpOGt(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kLe:
      if (!is_float_op) {
        result = builder_.CreateICmpSLe(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpOLe(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kGe:
      if (!is_float_op) {
        result = builder_.CreateICmpSGe(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpOGe(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kEq:
      if (!is_float_op) {
        result = builder_.CreateICmpEq(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpOEq(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kNeq:
      if (!is_float_op) {
        result = builder_.CreateICmpNe(lhs, rhs, "cmp");
      } else {
        result = builder_.CreateFCmpUNe(lhs, rhs, "cmp");
      }
      break;
    case BinaryOperator::kLAnd:
      NOTREACHED();
      break;
    case BinaryOperator::kLOr:
      NOTREACHED();
      break;
    case BinaryOperator::kAssign:
      NOTREACHED();
      break;
  }

  // Convert type to match the dest type.
  DCHECK(result);
  if (result->type() != bin_op->type()) {
    if (Type::IsInt1(result->type()) && Type::IsInt(bin_op->type())) {
      result = builder_.CreateZExtInst(result, bin_op->type(), "conv");
    }
  }

  return result;
}

Instruction* IREmitter::EmitLogicalAndExpr(Type* result_type, Expression* lhs,
                                           Expression* rhs) {
  BasicBlock* cont_block = BasicBlock::Create(ctx_, "land.end", *function_);
  BasicBlock* rhs_block = BasicBlock::Create(ctx_, "land.rhs", *function_);

  // Branch on lhs first, if it is false, go to the failure (cont) block.
  EmitBranchOnBoolExpr(lhs, rhs_block, cont_block);

  PHINode* phi = PHINode::Create(Type::GetInt1Type(ctx_), 2);
  phi->InsertInto(cont_block);

  for (pred_iterator pi = pred_begin(cont_block); pi != pred_end(cont_block);
       ++pi) {
    phi->AddIncoming(ConstantInt::GetBool(ctx_, false), *pi);
  }

  EmitBlock(rhs_block);
  Value* rhs_cond = EvaluateExprAsBool(rhs);

  // Re-acquire rhs block, as there may be subblocks inserted in
  // EvaluateExprAsBool.
  rhs_block = builder_.insert_block();

  EmitBlock(cont_block);
  phi->AddIncoming(rhs_cond, rhs_block);

  return builder_.CreateZExtInst(phi, result_type, "land.ext");
}

Instruction* IREmitter::EmitLogicalOrExpr(Type* result_type, Expression* lhs,
                                          Expression* rhs) {
  BasicBlock* cont_block = BasicBlock::Create(ctx_, "lor.end", *function_);
  BasicBlock* rhs_block = BasicBlock::Create(ctx_, "lor.rhs", *function_);

  // Branch on lhs first, if it is true, go to the success (cont) block.
  EmitBranchOnBoolExpr(lhs, cont_block, rhs_block);

  PHINode* phi = PHINode::Create(Type::GetInt1Type(ctx_), 2);
  phi->InsertInto(cont_block);

  for (pred_iterator pi = pred_begin(cont_block); pi != pred_end(cont_block);
       ++pi) {
    phi->AddIncoming(ConstantInt::GetBool(ctx_, true), *pi);
  }

  EmitBlock(rhs_block);
  Value* rhs_cond = EvaluateExprAsBool(rhs);

  // Re-acquire rhs block, as there may be subblocks inserted in
  // EvaluateExprAsBool.
  rhs_block = builder_.insert_block();

  EmitBlock(cont_block);
  phi->AddIncoming(rhs_cond, rhs_block);

  return builder_.CreateZExtInst(phi, result_type, "lor.ext");
}

void IREmitter::EmitBranchOnBoolExpr(Expression* cond, BasicBlock* true_block,
                                     BasicBlock* false_block) {
  if (auto* bin_op = DynamicTo<BinaryOperation>(cond)) {
    if (bin_op->op() == BinaryOperator::kLAnd) {
      BasicBlock* lhs_true =
          BasicBlock::Create(ctx_, "land.lhs.true", *function_);
      EmitBranchOnBoolExpr(bin_op->lhs(), lhs_true, false_block);
      EmitBlock(lhs_true);
      EmitBranchOnBoolExpr(bin_op->rhs(), true_block, false_block);
      return;
    }
    if (bin_op->op() == BinaryOperator::kLOr) {
      BasicBlock* lhs_false =
          BasicBlock::Create(ctx_, "lor.lhs.false", *function_);
      EmitBranchOnBoolExpr(bin_op->lhs(), true_block, lhs_false);
      EmitBlock(lhs_false);
      EmitBranchOnBoolExpr(bin_op->rhs(), true_block, false_block);
      return;
    }
  }

  if (auto* uop = DynamicTo<UnaryOperation>(cond)) {
    // TDOO:
    (void)uop;
    NOTREACHED();
    return;
  }

  // Emit code with general cases.
  Value* cond_value = EvaluateExprAsBool(cond);
  builder_.CreateCondBr(cond_value, true_block, false_block);
}

void IREmitter::EmitBlock(BasicBlock* basic_block, bool is_finished) {
  BasicBlock* current_basic_block = builder_.insert_block();

  // Fall out of the current block if necessary.
  EmitBranch(basic_block);

  if (is_finished && basic_block->use_empty()) {
    delete basic_block;
    return;
  }

  // Place the block after the current block.
  basic_block->InsertAfter(current_basic_block);

  builder_.SetInsertPoint(basic_block);
}

void IREmitter::EmitBranch(BasicBlock* target) {
  BasicBlock* current_basic_block = builder_.insert_block();

  if (!current_basic_block || current_basic_block->terminator()) {
    // The previous block is already terminated
  } else {
    // Otherwise, create a fall-through branch.
    builder_.CreateBr(target);
  }

  builder_.ClearInsertionPoint();
}

Value* IREmitter::EvaluateExprAsBool(Expression* expr) {
  Value* result = EmitExpression(expr);
  return EmitConversionToBool(result);
}

Value* IREmitter::EmitConversionToBool(Value* value) {
  Type* type = value->type();
  if (Type::IsFloat(type)) {
    Value* zero = Constant::GetNullValue(type);
    return builder_.CreateFCmpUNe(value, zero, "tobool");
  }

  if (Type::IsInt(type)) {
    return EmitIntToBoolConversion(value);
  }

  DCHECK(Type::IsInt1(type));
  return value;
}

Value* IREmitter::EmitIntToBoolConversion(Value* value) {
  if (auto* zext = DynamicTo<ZExtInst>(value)) {
    if (Type::IsInt1(zext->src_type())) {
      Value* result = zext->op(0);
      if (zext->use_empty()) {
        zext->RemoveFromList();
      }
      return result;
    }
  }
  Value* zero = Constant::GetNullValue(value->type());
  return builder_.CreateICmpNe(value, zero, "tobool");
}

void IREmitter::VisitReturnStatement(ReturnStatement* return_stmt) {
  if (!return_stmt->expression()) {
    builder_.CreateRetVoid();
    return;
  }

  Value* retval = EmitExpression(return_stmt->expression());
  builder_.CreateRet(retval);
}

Value* IREmitter::EmitDeclarationReference(DeclarationReference* decl_ref) {
  Value* value = ResolveDeclrationReference(decl_ref);

  return builder_.CreateLoad(decl_ref->type(), value, "");
}

Value* IREmitter::ResolveDeclrationReference(DeclarationReference* decl_ref) {
  // Find declaration from local
  auto it = local_decl_map_.find(decl_ref->declaration());
  if (it != local_decl_map_.end()) {
    return it->second;
  }

  // Decl is not found from local, it must be in the global
  return module_.symbol_table().Lookup(decl_ref->name());
}

Value* IREmitter::EmitImplicitCast(ImplicitCastExpression* expr) {
  Type* type = expr->type();
  auto* sub_expression = expr->sub_expression();

  if (auto* integer_literal = DynamicTo<IntegerLiteral>(sub_expression)) {
    if (Type::IsFloat(type)) {
      return ConstantFP::Get(ctx_,
                             static_cast<float>(integer_literal->value()));
    } else {
      return ConstantInt::Get(ctx_, integer_literal->value());
    }
  }

  if (auto* floating_literal = DynamicTo<FloatingLiteral>(sub_expression)) {
    if (Type::IsInt(type)) {
      return ConstantInt::Get(ctx_,
                              static_cast<int>(floating_literal->value()));
    } else {
      return ConstantFP::Get(ctx_, floating_literal->value());
    }
  }

  // Perform type cast
  Value* value = EmitExpression(sub_expression);
  if (Type::IsFloat(type)) {
    DCHECK(value->type() == Type::GetIntType(ctx_));
    return builder_.CreateSIToFP(value, type, "conv");
  }

  DCHECK(Type::IsInt(type));
  DCHECK(value->type() == Type::GetFloatType(ctx_));
  return builder_.CreateFPToSIInst(value, type, "conv");
}

}  // namespace sysy
