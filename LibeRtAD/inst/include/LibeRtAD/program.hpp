#ifndef LIBERTAD_PROGRAM_HPP
#define LIBERTAD_PROGRAM_HPP

// Compatibility facade for existing R-package consumers. New R adapters may
// include program_r.hpp explicitly; standalone native consumers should include
// program_native.hpp and construct NativeProgram from ProgramIR.
// Keep this facade while downstream packages use Program(Rcpp::List), program
// handles and the scalar helpers exported historically by this header.
#include <LibeRtAD/program_r.hpp>

#endif
