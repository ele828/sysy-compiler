#pragma once

#include <pthread.h>

#include "base/linked_list.h"
#include "base/pass_key.h"
#include "base/type_casts.h"
#include "core/global_context.h"
#include "ir/user.h"
#include "ir/value.h"

namespace sysy {

class BasicBlock;

class Instruction : public User, public base::LinkNode<Instruction> {
  using Base = base::LinkNode<Instruction>;

 public:
  enum Operation {
    // First instruction must start from 1, since it uses value id slot.
    kUnary = 1,
    kAlloca,
    kLoad,
    kCast,
    kSIToFP,
    kFPToSI,
    kZExt,
    kCastEnd,
    kUnaryEnd,

    kBinary,
    kAdd,
    kFAdd,
    kSub,
    kFSub,
    kMul,
    kFMul,
    kDiv,
    kFDiv,
    kRem,
    kFRem,
    kBinaryEnd,

    kStore,

    kCmp,
    kICmp,
    kFCmp,
    kCmpEnd,

    kTerm,
    kReturn,
    kBranch,
    kTermEnd,

    kPHI,
  };

  using InsertPoint = base::LinkedList<Instruction>::Iterator;

  void Destroy(uint32_t op, PassKey<Value>);

  Operation op_code() const {
    return static_cast<Operation>(id() - Value::kInstruction);
  }

  void InsertInto(BasicBlock* basic_block, InsertPoint insert_before = nullptr);

  void InsertAfter(InsertPoint insert_after);

  BasicBlock* parent() { return parent_; }
  const BasicBlock* parent() const { return parent_; }

  bool is_terminator() const {
    return op_code() > Operation::kTerm && op_code() < Operation::kTermEnd;
  }

  static bool classof(const Value& v) { return v.id() >= Value::kInstruction; }

 protected:
  Instruction(Operation op, Type* type, AllocInfo alloc_info);

  Instruction(Operation op, Type* type, HungOffAllocInfo alloc_info);

  ~Instruction() = default;

 private:
  // Hide these two methods for now since these methods won't update parent.
  using Base::InsertAfter;
  using Base::InsertBefore;

  BasicBlock* parent_{};

  friend Value;
};

class UnaryInstruction : public Instruction {
  constexpr static AllocInfo alloc_info{.num_ops = 1};

 public:
  static bool classof(const Instruction& v) {
    Operation op = static_cast<Operation>(v.id());
    return op >= kUnary && op <= kUnaryEnd;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

  void* operator new(size_t size) {
    return User::operator new(size, alloc_info);
  }

 protected:
  UnaryInstruction(Operation operation, Type* type, Value* value)
      : Instruction(operation, type, alloc_info) {
    op<0>() = value;
  }
};

class BinaryInstruction : public Instruction {
  constexpr static AllocInfo alloc_info{.num_ops = 2};

 public:
  BinaryInstruction(Operation bin_op, Value* lhs, Value* rhs);

  void* operator new(size_t size) {
    return User::operator new(size, alloc_info);
  }

  Value* lhs() const { return op<0>(); }

  Value* rhs() const { return op<1>(); }

  static bool classof(const Instruction& i) {
    return i.op_code() >= Operation::kBinary &&
           i.op_code() <= Operation::kBinaryEnd;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class AllocaInst : public UnaryInstruction {
 public:
  explicit AllocaInst(Type* type);

  Type* allocated_type() const { return allocated_type_; }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kAlloca;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 private:
  Type* allocated_type_;
};

class LoadInst : public UnaryInstruction {
 public:
  LoadInst(Type* type, Value* ptr);

  Value* pointer() { return op<0>(); }
  const Value* pointer() const { return op<0>(); }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kLoad;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class CastInst : public UnaryInstruction {
 public:
  Value* src() const { return op<0>(); }

  Type* src_type() const { return op<0>()->type(); }
  Type* dest_type() const { return type(); }

  static bool classof(const Instruction& i) {
    return i.op_code() >= Operation::kCast &&
           i.op_code() <= Operation::kCastEnd;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 protected:
  CastInst(Operation op, Type* type, Value* value);
};

class SIToFPInst : public CastInst {
 public:
  SIToFPInst(Type* type, Value* value);

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kSIToFP;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class FPToSIInst : public CastInst {
 public:
  FPToSIInst(Type* type, Value* value);

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kFPToSI;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class ZExtInst : public CastInst {
 public:
  ZExtInst(Type* type, Value* value);

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kZExt;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class StoreInst : public Instruction {
  constexpr static AllocInfo alloc_info{.num_ops = 2};

 public:
  StoreInst(Value* value, Value* ptr);

  Value* value() { return op<0>(); }
  const Value* value() const { return op<0>(); }

  Value* pointer() { return op<1>(); }
  const Value* pointer() const { return op<1>(); }

  void* operator new(size_t size) {
    return User::operator new(size, alloc_info);
  }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kStore;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class CmpInst : public Instruction {
  constexpr static AllocInfo alloc_info{.num_ops = 2};

 public:
  enum Predicate {
    kICmpEq,
    kICmpNe,
    kICmpSGt,
    kICmpSGe,
    kICmpSLt,
    kICmpSLe,

    kFCmpOEq,
    kFCmpOGt,
    kFCmpOGe,
    kFCmpOLt,
    kFCmpOLe,
    kFCmpUNe,
  };

  void* operator new(size_t size) {
    return User::operator new(size, alloc_info);
  }

  Predicate predicate() const { return predicate_; }

  Value* lhs() const { return op<0>(); }

  Value* rhs() const { return op<1>(); }

  static bool classof(const Instruction& i) {
    return i.op_code() >= Operation::kCmp && i.op_code() <= Operation::kCmpEnd;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 protected:
  CmpInst(Operation operation, Type* type, Predicate pred, Value* lhs,
          Value* rhs);

 private:
  Predicate predicate_;
};

class ICmpInst : public CmpInst {
 public:
  ICmpInst(Predicate pred, Value* lhs, Value* rhs);

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kICmp;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class FCmpInst : public CmpInst {
 public:
  FCmpInst(Predicate pred, Value* lhs, Value* rhs);

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kFCmp;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }
};

class ReturnInst : public Instruction {
 public:
  static ReturnInst* Create(GlobalContext& context, Value* retval) {
    AllocInfo info{.num_ops = retval ? 1u : 0u};
    return new (info) ReturnInst(context, retval, info);
  }

  Value* return_value() const {
    return num_of_operands() != 0 ? op<0>() : nullptr;
  }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kReturn;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 private:
  ReturnInst(GlobalContext& context, Value* retval, AllocInfo info);
};

class BranchInst : public Instruction {
 public:
  static BranchInst* Create(BasicBlock* if_true) {
    AllocInfo info{.num_ops = 1};
    return new (info) BranchInst(if_true, info);
  }

  static BranchInst* Create(BasicBlock* if_true, BasicBlock* if_false,
                            Value* condition) {
    AllocInfo info{.num_ops = 3};
    return new (info) BranchInst(if_true, if_false, condition, info);
  }

  bool is_conditional() const { return num_of_operands() == 3; }

  bool is_unconditional() const { return num_of_operands() == 1; }

  Value* condition() const { return op<-3>(); }

  BasicBlock* successor(uint32_t i) {
    return DynamicTo<BasicBlock>((&op<-1>() - i)->get());
  }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kBranch;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 private:
  BranchInst(BasicBlock* if_true, AllocInfo alloc_info);

  BranchInst(BasicBlock* if_true, BasicBlock* if_false, Value* condition,
             AllocInfo alloc_info);
};

class PHINode : public Instruction {
  constexpr static HungOffAllocInfo alloc_info;

 public:
  static PHINode* Create(Type* type, uint32_t num_reserved_value) {
    return new (alloc_info) PHINode(type, num_reserved_value);
  }

  void AddIncoming(Value* value, BasicBlock* basic_block) {
    if (num_of_operands() == reserved_space_) {
      GrowOperands();
    }

    set_num_of_hung_off_operands(num_of_operands() + 1);
    set_incoming_value(num_of_operands() - 1, value);
    set_incoming_block(num_of_operands() - 1, basic_block);
  }

  Value* get_incoming_value(uint32_t index) const {
    DCHECK(index < num_of_operands());
    return op(index).get();
  }

  void set_incoming_value(uint32_t index, Value* value) {
    DCHECK(index < num_of_operands());
    op(index) = value;
  }

  BasicBlock* get_incoming_block(uint32_t index) const {
    DCHECK(index < num_of_operands());
    return block_begin()[index];
  }

  void set_incoming_block(uint32_t index, BasicBlock* basic_block) {
    DCHECK(index < num_of_operands());
    const_cast<BasicBlock**>(block_begin())[index] = basic_block;
  }

  size_t num_of_incoming_values() const { return num_of_operands(); }

  BasicBlock* const* block_begin() const {
    return reinterpret_cast<BasicBlock* const*>(operands() + reserved_space_);
  }

  BasicBlock* const* block_end() const {
    return block_begin() + num_of_operands();
  }

  static bool classof(const Instruction& i) {
    return i.op_code() == Operation::kPHI;
  }

  static bool classof(const Value& v) {
    return IsA<Instruction>(v) && classof(To<Instruction>(v));
  }

 private:
  PHINode(Type* type, size_t num_reserved_values);

  void GrowOperands();

  uint32_t reserved_space_;
};

}  // namespace sysy
