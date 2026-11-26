#pragma once

#include <cstddef>
#include <iterator>

#include "base/iterator_range.h"
#include "base/type_casts.h"
#include "core/symbol_table.h"
#include "core/type.h"
#include "ir/use.h"

namespace sysy {

class Constant;
class ConstantData;
class Instruction;

class Value {
 public:
  enum ValueID : uint8_t {
    kArgument,
    kBasicBlock,

    kConstant,
    kFunction,
    kGlobalVariable,

    kConstantData,
    kConstantInt,
    kConstantFP,
    kConstantDataEnd,

    kConstantArray,
    kConstantEnd,

    kInstruction,
    // The following is reserved for various instruction types.
  };

  void DeleteValue();

  void AddUse(Use* use) {
    if (has_use_list()) {
      use->AddToList(&use_list_);
    }
  }

  ValueID id() const { return static_cast<ValueID>(id_); }

  Type* type() const { return type_; }

  GlobalContext& context() const { return type_->context(); }

  bool has_use_list() const { return !IsA<ConstantData>(this); }

  bool use_empty() const { return use_list_ == nullptr; }

  void SetName(std::string_view name);

  bool has_name() const { return has_name_; }

  std::string_view name() const;

  template <typename UseTy>
  class use_iterator_impl {
   public:
    using iterator_category = std::forward_iterator_tag;
    using value_type = UseTy;
    using difference_type = std::ptrdiff_t;
    using pointer = value_type*;
    using reference = value_type&;

    use_iterator_impl() : use_() {}

    bool operator==(const use_iterator_impl& x) const { return use_ == x.use_; }
    bool operator!=(const use_iterator_impl& x) const { return !operator==(x); }

    // pre-increment
    use_iterator_impl& operator++() const {
      DCHECK(use_);
      use_ = use_->next();
      return *this;
    }

    // post-increment
    use_iterator_impl operator++(int) {
      auto tmp = *this;
      ++*this;
      return tmp;
    }

    UseTy& operator*() const {
      DCHECK(use_);
      return *use_;
    }

    UseTy* operator->() const { return &operator*(); }

    // NOLINTNEXTLINE
    operator use_iterator_impl<const UseTy>() const {
      return use_iterator_impl<const UseTy>(use_);
    }

   private:
    explicit use_iterator_impl(UseTy* use) : use_(use) {}

    UseTy* use_;

    friend class Value;
  };
  static_assert(std::forward_iterator<use_iterator_impl<Use>>);

  template <typename UserTy>
  class user_iterator_impl {
   public:
    using iterator_category = std::forward_iterator_tag;
    using value_type = UserTy*;
    using difference_type = std::ptrdiff_t;
    using pointer = value_type*;
    using reference_type = value_type&;

    user_iterator_impl() : use_it_() {}

    bool operator==(const user_iterator_impl& x) const {
      return use_it_ == x.use_it_;
    }
    bool operator!=(const user_iterator_impl& x) const { !operator==(x); }

    bool at_end() const { return *this == user_iterator_impl(); }

    // pre-increment
    user_iterator_impl& operator++() {
      ++use_it_;
      return *this;
    }

    // post-increment
    user_iterator_impl operator++(int) {
      auto tmp = *this;
      ++*this;
      return tmp;
    }

    // Get a pointer to the current user.
    UserTy* operator*() const { return use_it_->user(); }

    UserTy* operator->() const { return operator*(); }

    // NOLINTNEXTLINE
    operator user_iterator_impl<const UserTy>() const {
      return use_iterator_impl<const UserTy>(*use_it_);
    }

    Use& use() const { return *use_it_; }

   private:
    use_iterator_impl<Use> use_it_;

    explicit user_iterator_impl(Use* u) : use_it_(u) {}

    friend class Value;
  };
  static_assert(std::forward_iterator<user_iterator_impl<User>>);

  using use_iterator = use_iterator_impl<Use>;
  using const_use_iterator = use_iterator_impl<const Use>;
  using user_iterator = user_iterator_impl<User>;
  using const_user_iterator = user_iterator_impl<const User>;

  use_iterator use_begin() { return use_iterator(use_list_); }
  const_use_iterator use_begin() const { return const_use_iterator(use_list_); }

  use_iterator use_end() { return use_iterator(); }
  const_use_iterator use_end() const { return const_use_iterator(); }

  base::iterator_range<use_iterator> uses() {
    return base::make_range(use_begin(), use_end());
  }
  base::iterator_range<const_use_iterator> uses() const {
    return base::make_range(use_begin(), use_end());
  }

  user_iterator user_begin() { return user_iterator(use_list_); }
  const_user_iterator user_begin() const {
    return const_user_iterator(use_list_);
  }

  user_iterator user_end() { return user_iterator(); }
  const_user_iterator user_end() const { return const_user_iterator(); }

  base::iterator_range<user_iterator> users() {
    return base::make_range(user_begin(), user_end());
  }
  base::iterator_range<const_user_iterator> users() const {
    return base::make_range(user_begin(), user_end());
  }

 protected:
  Value(ValueID id, Type* type);

  ~Value();

  uint8_t num_user_operands() const { return num_user_operands_; }

  void set_num_user_operands(uint8_t num_user_operands) {
    DCHECK(num_user_operands <= 127);
    num_user_operands_ = num_user_operands;
  }

 private:
  SymbolTable* GetSymbolTable();
  void DestroyName();

  uint8_t id_;
  bool has_name_ : 1;
  uint8_t num_user_operands_ : 7;

  Type* type_;
  Use* use_list_{};
};

struct ValueDeleter {
  void operator()(Value* value) { value->DeleteValue(); }
};

template <typename T>
using unique_value = std::unique_ptr<T, ValueDeleter>;

template <>
struct base::DowncastTraits<Constant> {
  static bool AllowFrom(const Value& v) {
    return v.id() >= Value::kConstant && v.id() <= Value::kConstantEnd;
  }
};

template <>
struct base::DowncastTraits<Instruction> {
  static bool AllowFrom(const Value& v) {
    return v.id() >= Value::kInstruction;
  }
};

template <>
struct base::DowncastTraits<ConstantData> {
  static bool AllowFrom(const Value& v) {
    return v.id() >= Value::kConstantData && v.id() <= Value::kConstantDataEnd;
  }
};

}  // namespace sysy
