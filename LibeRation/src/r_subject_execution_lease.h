#ifndef LIBERATION_R_SUBJECT_EXECUTION_LEASE_H
#define LIBERATION_R_SUBJECT_EXECUTION_LEASE_H

#include <Rcpp.h>

namespace liberation {

// The R-facing lifetime boundary for persistent native subject execution.
// Borrowed ModelEngine/ObjectiveTape pointers and subject views may outlive the
// R orchestration frame that supplied them. Retain their R owners together,
// without cloning any tape, list, data frame, or underlying numerical column.
// Rcpp's preserving members also release every acquired root if a later member
// or the enclosing execution-context constructor throws.
//
// Construct and destroy only on R's main thread. Native workers must use their
// existing native views/buffers, never these R accessors. An execution context
// declares this lease before all of its native members, so the lease is released
// last, after worker pools have joined and owned retapes have been destroyed.
class RSubjectExecutionLease {
 public:
  // Fixed-ETA objectives only borrow tapes: do not retain unused engine/data.
  explicit RSubjectExecutionLease(const Rcpp::List& tapes)
      : tape_roots_(tapes) {}

  RSubjectExecutionLease(SEXP engine, const Rcpp::List& tapes,
                         const Rcpp::List& subjects)
      : engine_root_(engine), tape_roots_(tapes), subject_roots_(subjects) {}

  RSubjectExecutionLease(const RSubjectExecutionLease&) = delete;
  RSubjectExecutionLease& operator=(const RSubjectExecutionLease&) = delete;

  SEXP engine() const { return engine_root_; }
  const Rcpp::List& tapes() const { return tape_roots_; }
  const Rcpp::List& subjects() const { return subject_roots_; }

 private:
  Rcpp::RObject engine_root_;
  Rcpp::List tape_roots_;
  Rcpp::List subject_roots_;
};

}  // namespace liberation

#endif  // LIBERATION_R_SUBJECT_EXECUTION_LEASE_H
