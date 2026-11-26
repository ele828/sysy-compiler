#pragma once

#include <utility>

namespace sysy::base {

template <typename IteratorT>
class iterator_range {
 public:
  iterator_range(IteratorT begin_iterator, IteratorT end_iterator)
      : begin_iterator_(begin_iterator), end_iterator_(end_iterator) {}

  IteratorT begin() const { return begin_iterator_; }
  IteratorT end() const { return end_iterator_; }
  bool empty() const { return begin_iterator_ == end_iterator_; }

 private:
  IteratorT begin_iterator_;
  IteratorT end_iterator_;
};

template <typename T>
iterator_range<T> make_range(T x, T y) {
  return iterator_range<T>(std::move(x), std::move(y));
}

}  // namespace sysy::base
