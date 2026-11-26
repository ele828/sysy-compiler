#pragma once

#include <cstddef>
#include <iterator>

#include "base/iterator_range.h"
#include "ir/basic_block.h"
#include "ir/instruction.h"
#include "ir/value.h"

namespace sysy {

template <typename BasicBlock, typename UserIterator>
class PredIterator {
  using Self = PredIterator<BasicBlock, UserIterator>;

 public:
  using iterator_category = std::forward_iterator_tag;
  using value_type = BasicBlock;
  using difference_type = std::ptrdiff_t;
  using pointer = value_type*;
  using reference = value_type&;

  PredIterator() = default;
  explicit PredIterator(BasicBlock* bb) : it_(bb->user_begin()) {
    AdvancePastNonTerminators();
  }
  PredIterator(BasicBlock* bb, bool) : it_(bb->user_end()) {}

  bool operator==(const Self& x) const { return it_ == x.it_; }
  bool operator!=(const Self& x) const { return !operator==(x); }

  reference operator*() const { return DynmiacTo<Instruction>(*it_)->parent(); }
  pointer operator->() const { return &operator*(); }

  // pre-increment
  Self& operator++() {
    ++it_;
    AdvancePastNonTerminators();
    return *this;
  }

  // post-increment
  Self& operator++(int) {
    Self tmp = *this;
    ++*this;
    return tmp;
  }

  Use& use() const { return it_.use(); }

 private:
  void AdvancePastNonTerminators() {
    // Loop to ignore non-termiantor uses (e.g BlockAddresses [we don't
    // currently support this yet])
    while (!it_.at_end()) {
      if (auto* inst = DynamicTo<Instruction>(*it_)) {
        DCHECK(inst->is_terminator());
        break;
      }

      ++it_;
    }
  }

  UserIterator it_;
};

using pred_iterator = PredIterator<BasicBlock, Value::user_iterator>;
using const_pred_iterator =
    PredIterator<const BasicBlock, Value::const_user_iterator>;
using pred_range = base::iterator_range<pred_iterator>;
using const_pred_range = base::iterator_range<const_pred_iterator>;

inline pred_iterator pred_begin(BasicBlock* bb) { return pred_iterator(bb); }
inline const_pred_iterator pred_begin(const BasicBlock* bb) {
  return const_pred_iterator(bb);
}
inline pred_iterator pred_end(BasicBlock* bb) {
  return pred_iterator(bb, true);
}
inline const_pred_iterator pred_end(const BasicBlock* bb) {
  return const_pred_iterator(bb, true);
}
inline bool pred_empty(const BasicBlock* bb) {
  return pred_begin(bb) == pred_end(bb);
}

inline uint32_t pred_size(const BasicBlock* bb) {
  return std::distance(pred_begin(bb), pred_end(bb));
}
inline pred_range predecessors(BasicBlock* bb) {
  return pred_range(pred_begin(bb), pred_end(bb));
}
inline const_pred_range predecessors(const BasicBlock* bb) {
  return const_pred_range(pred_begin(bb), pred_end(bb));
}

}  // namespace sysy
