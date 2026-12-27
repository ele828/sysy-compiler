#include "core/global_context.h"

namespace sysy {

GlobalContext::GlobalContext()
    : void_type_(zone()->New<BuiltinType>(*this, BuiltinType::Kind::kVoid)),
      int_type_(zone()->New<BuiltinType>(*this, BuiltinType::Kind::kInt)),
      int1_type_(zone()->New<BuiltinType>(*this, BuiltinType::Kind::kInt1)),
      float_type_(zone()->New<BuiltinType>(*this, BuiltinType::Kind::kFloat)),
      pointer_type_(zone()->New<PointerType>(*this)),
      label_type_(zone()->New<LabelType>(*this)) {}

GlobalContext::~GlobalContext() = default;

ValueName* GlobalContext::CreateValueName(const Value* value,
                                          std::string_view name) {
  auto result = value_names_.emplace(value, name);
  DCHECK(result.second);
  return &result.first->second;
}

void GlobalContext::RemoveValueName(const Value* value) {
  auto it = value_names_.find(value);
  if (it != value_names_.end()) {
    value_names_.erase(it);
  }
}

ValueName* GlobalContext::GetValueName(const Value* value) {
  auto it = value_names_.find(value);
  if (it != value_names_.end()) {
    return &it->second;
  }
  return nullptr;
}

}  // namespace sysy
