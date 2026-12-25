#ifndef LIBASR_CODEGEN_LLVM_REDUCTIONS_H
#define LIBASR_CODEGEN_LLVM_REDUCTIONS_H

namespace llvm {
    class Function;
    class LoopInfo;
    class ScalarEvolution;
    class LoopInfo;
    class TargetMachine;
}

namespace LCompilers {

    // On x86 with AVX, replaces vectorized sums of the squares of three
    // vector components with pairwise horizontal reductions. See
    // llvm_reductions.cpp. Runs on optimized (vectorized) IR; `tm` decides
    // the subtarget of `f`. Returns whether `f` changed.
    bool recombine_horizontal_reductions(llvm::Function &f,
        const llvm::TargetMachine &tm);

    // A cheap test, run before the late cleanup that precedes
    // recombine_horizontal_reductions: whether `f` is a definition for x86
    // with AVX that contains a fast addition of double vectors whose every
    // lane is a sum of three squares, where every rewrite starts. Only such
    // functions get the late cleanup and the rewrite. A rewrite that fires
    // then runs one module-level O1 cleanup, which also revisits the other
    // functions.
    bool may_recombine_horizontal_reductions(const llvm::Function &f,
        const llvm::TargetMachine &tm);

    // Compares the elements of an integer array with a loop variable in the
    // kind of the array, as in `any(index == i)` in a loop over `i`. LLVM
    // extends both to the 64 bits of an address, which doubles or quadruples
    // the work of the vectorized comparison. Runs before the vectorizers.
    // Returns whether `f` was changed.
    bool narrow_widened_comparisons(llvm::Function &f, const llvm::LoopInfo &loops,
        llvm::ScalarEvolution &se);

    // Splits the vector loads of neighboring array descriptor fields that the
    // SLP vectorizer forms, which stall on the scalar stores of the caller.
    // Runs on optimized IR.
    void split_descriptor_loads(llvm::Function &f);

    // Keeps the SLP vectorizer from combining the loads of a few elements of
    // a dummy argument, which the caller has just stored one by one. Runs
    // before the vectorizers; `unprotect_short_vector_loads` reverts it after
    // all IR optimizations.
    bool protect_short_vector_loads(llvm::Function &f, const llvm::LoopInfo &loops);
    void unprotect_short_vector_loads(llvm::Function &f);

    // On x86 with fast math, keeps the products that a loop accumulates in a
    // scalar, as in `s = s + a(k)*b(k)`, from being fused with the additions,
    // which would make the loop slower. Runs on optimized IR, after every
    // pass that may vectorize the loop.
    void separate_accumulated_products(llvm::Function &f,
        const llvm::TargetMachine &tm);

    // Lets LLVM 21 or newer vectorize the loops of MAXVAL and MINVAL of real
    // arrays without fast-math. Runs before the vectorizers and returns
    // whether `f` was changed; `expand_extremum_intrinsics` reverts what is
    // left of it after all IR optimizations. See llvm_reductions.cpp.
    bool use_extremum_intrinsics(const llvm::LoopInfo &loops);
    void expand_extremum_intrinsics(llvm::Function &f);

} // namespace LCompilers

#endif // LIBASR_CODEGEN_LLVM_REDUCTIONS_H
