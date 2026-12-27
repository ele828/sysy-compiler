#pragma once

#include "base/iterator_range.h"
#include "base/linked_list.h"
#include "core/global_context.h"
#include "ir/instruction.h"
#include "ir/value.h"

namespace sysy {

class Function;

class BasicBlock : public Value, public base::LinkNode<BasicBlock> {
 public:
  using InstListType = base::LinkedList<Instruction>;

  ~BasicBlock();

  static BasicBlock* Create(GlobalContext& ctx, std::string name) {
    return new BasicBlock(ctx, name);
  }

  Function* parent() { return parent_; }
  const Function* parent() const { return parent_; }

  auto inst_list() {
    return base::make_range(inst_list_.begin(), inst_list_.end());
  }

  const Instruction* terminator() const {
    if (inst_list_.empty() || !inst_list_.tail()->value()->is_terminator()) {
      return nullptr;
    }
    return inst_list_.tail()->value();
  }

  void InsertInto(Function* function, BasicBlock* insert_before = nullptr);

  void InsertAfter(BasicBlock* insert_after);

  void RemoveFromParent();

  void AppendInstruction(base::PassKey<Instruction>, Instruction* instruction);

  static bool classof(const Value& v) { return v.id() == ValueID::kBasicBlock; }

 private:
  BasicBlock(GlobalContext& ctx, std::string_view name);

  // Hide methods from LinkNode and only allow BasicBlock's version.
  using base::LinkNode<BasicBlock>::InsertAfter;
  using base::LinkNode<BasicBlock>::InsertBefore;
  using base::LinkNode<BasicBlock>::RemoveFromList;

  void SetParent(Function* parent);

  Function* parent_{};
  InstListType inst_list_;
};

}  // namespace sysy
