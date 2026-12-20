The fixture contains 400 synthetic covering problems and results produced by
compiling the user-supplied INSMIN and RANDU routines without changing them.
Only a test driver and COMMON declarations were supplied around the routines.
Compiler: GNU Fortran 12.2, -std=legacy -ffixed-line-length-none -fwrapv.
Original source: localiz(2).f
Original complete-source SHA-256: 5096b7884cb232e14994e78d8ab452d8516ebe6b98da2560ee1a779e3986a6bb

Tests compare the public scia_localize_classic(..., algorithm="legacy_greedy")
interface against those results. They retain the RNG state across all problems
and cover fixity levels 0, 1, 2 and 9, including gaps and infeasible covers.
No original private data or Fortran source is redistributed.

This is a routine-level test under the same coverage matrices. It is not a
blanket certificate of identity with every old full executable or imputation.
