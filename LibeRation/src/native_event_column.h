#ifndef LIBERATION_NATIVE_EVENT_COLUMN_H
#define LIBERATION_NATIVE_EVENT_COLUMN_H
#include <limits>
#include <stdexcept>
#include <string>
#include <utility>

namespace liberation {

// Read-only numerical column/range contract. Addresses and missing-value tokens
// are resolved by the owning adapter before execution. No R access, allocation,
// ownership transfer, coercion, or ALTREP realization occurs during row access.
class NativeEventColumn {
 public:
  enum class Storage { missing, real, integer, unsupported };
  NativeEventColumn() = default;
  NativeEventColumn(Storage storage, const double* real, const int* integer,
                    int start, int rows, bool subject_id, double fallback,
                    int missing_integer, double missing_real, std::string name)
      : storage_(storage), real_(real), integer_(integer), start_(start),
        rows_(rows), subject_id_(subject_id), fallback_(fallback),
        missing_integer_(missing_integer), missing_real_(missing_real),
        name_(std::move(name)) {}

  double operator[](int row) const {
    if (row < 0 || row >= rows_) {
      throw std::out_of_range("Event-data row is outside the active column view.");
    }
    if (subject_id_) return 1.0;
    if (storage_ == Storage::missing) return fallback_;
    const int source = start_ + row;
    if (storage_ == Storage::real) return real_[source];
    if (storage_ == Storage::integer) {
      const int value = integer_[source];
      return value == missing_integer_ ? missing_real_ : static_cast<double>(value);
    }
    throw std::invalid_argument("Event-data column '" + name_ + "' must be numeric.");
  }
  int size() const { return rows_; }

 private:
  Storage storage_ = Storage::missing;
  const double* real_ = nullptr;
  const int* integer_ = nullptr;
  int start_ = 0;
  int rows_ = 0;
  bool subject_id_ = false;
  double fallback_ = std::numeric_limits<double>::quiet_NaN();
  int missing_integer_ = std::numeric_limits<int>::min();
  double missing_real_ = std::numeric_limits<double>::quiet_NaN();
  std::string name_;
};

}  // namespace liberation
#endif  // LIBERATION_NATIVE_EVENT_COLUMN_H
