#pragma once

namespace sysy {

class User;
class Value;

// A Use represents the edge between a Value definition and its users.
class Use {
 public:
  explicit Use(User* parent) : parent_(parent) {}
  Use(const Use&) = delete;
  ~Use();

  Value* operator->() { return value_; }
  const Value* operator->() const { return value_; }

  void set(Value* value);

  Value* operator=(Value* rhs);
  const Use& operator=(const Use& rhs);

  // NOLINTNEXTLINE
  operator Value*() const { return value_; }
  Value* get() const { return value_; }

  User* user() const { return parent_; }

  Use* next() const { return next_; }

 private:
  void AddToList(Use** list);
  void RemoveFromList();

  Value* value_{};
  User* parent_{};
  Use* next_{};
  Use** prev_{};

  friend class Value;
};

}  // namespace sysy
