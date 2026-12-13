// Borrowed column-major numeric views. Ownership stays with the synchronous
// caller; no R headers, allocations, conversions or mutation are performed.
#ifndef LIBERATION_NATIVE_NUMERIC_VIEW_H
#define LIBERATION_NATIVE_NUMERIC_VIEW_H
#include <cstddef>
namespace liberation {
template <class T>
class ConstVectorView {
 public:
  ConstVectorView(const T* data, std::size_t size) : data_(data), size_(size) {}
  std::size_t size() const { return size_; }
  const T* data() const { return data_; }
  const T& operator[](std::size_t index) const { return data_[index]; }
 private:
  const T* data_;
  std::size_t size_;
};
class ConstMatrixView {
 public:
  ConstMatrixView(const double* data, int rows, int cols)
      : data_(data), rows_(rows), cols_(cols) {}
  int nrow() const { return rows_; }
  int ncol() const { return cols_; }
  double operator()(int row, int column) const {
    return data_[static_cast<std::size_t>(column) * rows_ + row];
  }
 private:
  const double* data_;
  int rows_, cols_;
};
}  // namespace liberation
#endif
