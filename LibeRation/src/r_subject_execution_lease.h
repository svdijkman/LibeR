#ifndef LIBERATION_R_SUBJECT_EXECUTION_LEASE_H
#define LIBERATION_R_SUBJECT_EXECUTION_LEASE_H

#include <Rcpp.h>
#include <unordered_set>

namespace liberation {

// The R-facing lifetime boundary for persistent native subject execution.
// Borrowed ModelEngine/ObjectiveTape pointers and subject views may outlive the
// R orchestration frame that supplied them. Only the slots for tape roots are
// private. The external pointers, engine, data and columns are never cloned.
// Rcpp's preserving members also release every acquired root if a later member
// or the enclosing execution-context constructor throws.
//
// Construct and destroy only on R's main thread. Native workers must use their
// existing native views/buffers, never these R accessors. An execution context
// declares this lease first, so remaining roots are released last, after worker
// pools have joined and owned retapes have been destroyed.
class RSubjectExecutionLease {
 public:
  // Fixed-ETA objectives only borrow tapes: do not retain unused engine/data.
  explicit RSubjectExecutionLease(const Rcpp::List& tapes)
      : tape_roots_(tapes.size()) {
    // An Rcpp::List copy aliases the caller's list. A separate slot for each
    // reference lets one subject relinquish a tape without affecting aliases
    // in another subject, the caller's list or another execution context.
    for (R_xlen_t i = 0; i < tapes.size(); ++i) {
      SET_VECTOR_ELT(tape_roots_, i, VECTOR_ELT(tapes, i));
    }
  }

  RSubjectExecutionLease(SEXP engine, const Rcpp::List& tapes,
                         const Rcpp::List& subjects)
      : RSubjectExecutionLease(tapes) {
    engine_root_ = engine;
    subject_roots_ = subjects;
  }

  RSubjectExecutionLease(const RSubjectExecutionLease&) = delete;
  RSubjectExecutionLease& operator=(const RSubjectExecutionLease&) = delete;

  SEXP engine() const { return engine_root_; }
  const Rcpp::List& tapes() const { return tape_roots_; }
  const Rcpp::List& subjects() const { return subject_roots_; }

  // Only after committing a replacement on the main thread, with no workers
  // using the old tape. R decides when the last reference is gone.
  void release_tape(std::size_t subject) {
    SET_VECTOR_ELT(tape_roots_, static_cast<R_xlen_t>(subject), R_NilValue);
  }

  Rcpp::List tape_profile() const {
    std::unordered_set<SEXP> distinct;
    R_xlen_t slots = 0;
    for (R_xlen_t i = 0; i < tape_roots_.size(); ++i) {
      SEXP root = VECTOR_ELT(tape_roots_, i);
      if (root == R_NilValue) continue;
      ++slots;
      distinct.insert(root);
    }
    return Rcpp::List::create(
      Rcpp::Named("borrowed_slots") = static_cast<double>(slots),
      Rcpp::Named("distinct_roots") = static_cast<double>(distinct.size()));
  }

 private:
  Rcpp::RObject engine_root_;
  Rcpp::List tape_roots_;
  Rcpp::List subject_roots_;
};

}  // namespace liberation

#endif  // LIBERATION_R_SUBJECT_EXECUTION_LEASE_H
