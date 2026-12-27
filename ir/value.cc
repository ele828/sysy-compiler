#include "ir/value.h"

#include "base/logging.h"
#include "base/pass_key.h"
#include "base/type_casts.h"
#include "core/global_context.h"
#include "ir/argument.h"
#include "ir/basic_block.h"
#include "ir/constants.h"
#include "ir/function.h"
#include "ir/global_variable.h"
#include "ir/instruction.h"
#include "ir/module.h"

namespace sysy {

Value::Value(ValueID id, Type* type)
    : id_(id), num_user_operands_(0), type_(type) {}

Value::~Value() {
  if (has_name()) {
    DestroyName();
  }
}

void Value::DeleteValue() {
  switch (id_) {
    case ValueID::kArgument:
      delete static_cast<Argument*>(this);
      break;
    case ValueID::kBasicBlock:
      delete static_cast<BasicBlock*>(this);
      break;
    case ValueID::kConstant:
      NOTREACHED();
      break;
    case ValueID::kFunction:
      delete static_cast<Function*>(this);
      break;
    case ValueID::kGlobalVariable:
      delete static_cast<GlobalVariable*>(this);
      break;
    case ValueID::kConstantData:
      NOTREACHED();
      break;
    case ValueID::kConstantInt:
      delete static_cast<ConstantInt*>(this);
      break;
    case ValueID::kConstantFP:
      delete static_cast<ConstantFP*>(this);
      break;
    case ValueID::kConstantArray:
      delete static_cast<ConstantArray*>(this);
      break;
    case ValueID::kConstantDataEnd:
      NOTREACHED();
      break;
    case ValueID::kConstantEnd:
      NOTREACHED();
      break;
    case ValueID::kInstruction:
      static_cast<Instruction*>(this)->Destroy(id_ - ValueID::kInstruction,
                                               PassKey<Value>());
      break;
  }
}

void Value::SetName(std::string_view name) {
  if (name.empty()) {
    return;
  }

  if (has_name()) {
    if (Value::name() == name) {
      return;
    }

    DestroyName();
  }

  auto* value_name = context().CreateValueName(this, name);
  has_name_ = true;

  auto* symbol_table = GetSymbolTable();
  if (!symbol_table) {
    return;
  }

  symbol_table->Register(this, *value_name);
}

std::string_view Value::name() const {
  if (!has_name()) return {};
  return *context().GetValueName(this);
}

void Value::DestroyName() {
  if (!has_name()) return;

  if (auto* symbol_table = GetSymbolTable()) {
    symbol_table->Erase(name());
  }

  context().RemoveValueName(this);
  has_name_ = false;
}

SymbolTable* Value::GetSymbolTable() {
  if (auto* function = DynamicTo<Function>(this)) {
    return &function->parent().symbol_table();
  } else if (auto* global_variable = DynamicTo<GlobalVariable>(this)) {
    return &global_variable->parent().symbol_table();
  } else if (auto* argument = DynamicTo<Argument>(this)) {
    return &argument->parent().symbol_table();
  } else if (auto* basic_block = DynamicTo<BasicBlock>(this)) {
    if (auto* function = basic_block->parent()) {
      return &function->symbol_table();
    }
    return nullptr;
  } else if (auto* instruction = DynamicTo<Instruction>(this)) {
    if (auto* basic_block = DynamicTo<BasicBlock>(instruction->parent())) {
      if (auto* function = basic_block->parent()) {
        return &function->symbol_table();
      }
      return nullptr;
    }
  }
  return nullptr;
}

}  // namespace sysy
