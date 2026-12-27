#pragma once

#include <algorithm>
#include <memory>
#include <string>
#include <string_view>
#include <unordered_map>

#include "base/logging.h"

namespace sysy {

class Value;

using ValueName = std::string;

class SymbolTable final {
 public:
  Value* Lookup(std::string_view name) {
    auto it = value_map_.find(name);
    if (it == value_map_.end()) return {};
    return it->second;
  }

  void Register(Value* value, ValueName& value_name) {
    if (!value_map_.contains(value_name)) {
      value_map_.emplace(value_name, value);
      return;
    }

    // Rename if naming conflicts.
    const size_t value_name_length = value_name.length();

    char buf[16];
    while (true) {
      auto [end_ptr, ec] =
          std::to_chars(buf, buf + sizeof(buf), ++unique_name_id_);
      DCHECK(ec == std::errc{});

      value_name.resize(value_name_length);
      value_name.append(buf, end_ptr);
      if (!value_map_.contains(value_name)) {
        value_map_.emplace(value_name, value);
        return;
      }
    }
  }

  void Erase(std::string_view name) { value_map_.erase(name); }

 private:
  using ValueMap = std::unordered_map<std::string_view, Value*>;
  ValueMap value_map_;

  uint32_t unique_name_id_{0};
};

}  // namespace sysy
