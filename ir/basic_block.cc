#include "ir/basic_block.h"

#include "base/logging.h"
#include "core/type.h"
#include "ir/function.h"
#include "ir/instruction.h"

namespace sysy {

// We use void type as basic block type here.
BasicBlock::BasicBlock(GlobalContext& ctx, std::string_view name)
    : Value(ValueID::kBasicBlock, LabelType::Get(ctx)) {
  SetName(name);
}

BasicBlock::~BasicBlock() {
  auto it = inst_list_.begin();
  while (it != inst_list_.end()) {
    auto* instr = it->value();
    ++it;
    instr->DeleteValue();
  }
}

void BasicBlock::SetParent(Function* new_parent) {
  if (new_parent == parent_) {
    return;
  }

  if (parent_) {
    auto& symbol_table = parent_->symbol_table();
    if (has_name()) {
      symbol_table.Erase(name());
    }
    for (auto& inst : inst_list_) {
      if (inst.has_name()) {
        symbol_table.Erase(inst.name());
      }
    }
  }

  parent_ = new_parent;
  if (parent_) {
    auto& symbol_table = parent_->symbol_table();
    if (has_name()) {
      symbol_table.Register(this, *context().GetValueName(this));
    }
    for (auto& inst : inst_list_) {
      if (inst.has_name()) {
        symbol_table.Register(&inst, *context().GetValueName(&inst));
      }
    }
  }
}

void BasicBlock::InsertInto(Function* function, BasicBlock* insert_before) {
  SetParent(function);
  if (!insert_before) {
    function->AppendBasicBlock({}, this);
  } else {
    base::LinkNode<BasicBlock>::InsertBefore(insert_before);
  }
}

void BasicBlock::InsertAfter(BasicBlock* insert_after) {
  DCHECK(insert_after);
  DCHECK(insert_after->parent());
  SetParent(insert_after->parent());
  base::LinkNode<BasicBlock>::InsertAfter(insert_after);
}

void BasicBlock::RemoveFromParent() {
  SetParent(nullptr);
  base::LinkNode<BasicBlock>::RemoveFromList();
}

void BasicBlock::AppendInstruction(base::PassKey<Instruction>,
                                   Instruction* instruction) {
  inst_list_.Append(instruction);
}

}  // namespace sysy
