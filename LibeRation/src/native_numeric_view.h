// Borrowed column-major numeric views. Ownership stays with the synchronous
// caller. Only MatrixOutputView writes to dedicated caller-provided storage.
#ifndef LIBERATION_NATIVE_NUMERIC_VIEW_H
#define LIBERATION_NATIVE_NUMERIC_VIEW_H
#include <cstddef>
#include <stdexcept>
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

// The caller provides a fresh, non-aliasing buffer. Validate both its actual
// extent and the requested shape before entering any numerical loop. Views
// never escape an evaluation or become part of a retained native result.
class MatrixOutputView {
 public:
  MatrixOutputView(double* data, std::size_t size, int rows, int cols)
      : data_(data), rows_(rows), cols_(cols) {
    if (!data || rows <= 0 || cols <= 0 ||
        size / rows != static_cast<std::size_t>(cols) || size % rows != 0) {
      throw std::invalid_argument("Invalid native matrix output buffer.");
    }
  }
  void require_shape(int rows, int cols) const {
    if (rows != rows_ || cols != cols_) {
      throw std::invalid_argument("Native matrix output dimensions do not match.");
    }
  }
  double& operator()(int row, int column) const {
    return data_[static_cast<std::size_t>(column) * rows_ + row];
  }
 private:
  double* data_;
  int rows_, cols_;
};
}  // namespace liberation
#endif
