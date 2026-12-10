#ifndef LFORTRAN_ASR_VERIFY_H
#define LFORTRAN_ASR_VERIFY_H

#include <libasr/asr.h>

namespace LCompilers {

    struct ASRVerifyOptions {
        // Whether ExternalSymbol targets may be followed. Off while a
        // modfile is being deserialized, where they are not yet resolved.
        bool check_external = true;
        bool require_main_program = false;
        // Set once the string_length_arguments pass has run, as the pass
        // manager does for the verification after it and every later pass:
        // every character dummy that ASRUtils::is_string_dummy_with_hidden_length()
        // selects must then have its hidden length dummy, and every call must
        // pass it. Only then are those trailing dummies hidden lengths rather
        // than explicit arguments.
        bool string_length_arguments = false;
        // Set once the string_format_array_args pass has run: every array
        // argument (and an array format) of a StringFormat, every array item
        // of a WRITE statement and an internal file that is an array must
        // then be of PointerArray physical type, with all its dimensions
        // present. An array item of a READ statement must be one too, unless
        // it is a descriptor that is not contiguous by construction.
        bool string_format_array_args = false;
        // Set once the intrinsic_function pass has run: no StorageSize
        // IntrinsicElementalFunction remains. The pass lowers each one to the
        // length of its character argument in bits.
        bool intrinsic_function = false;
        // With `intrinsic_function`: the pass left the bodies of the
        // procedures that another translation unit defines
        // (ASRUtils::is_defined_elsewhere) as they were, because only their
        // declarations are compiled here, so the check does not apply there.
        bool skip_bodies_defined_elsewhere = false;
        // Set once the nested_vars pass has run: a procedure no longer
        // refers to a variable of an enclosing procedure or main program
        // (other than a named constant, a variable in a common block or a
        // threadprivate variable), but to
        // its HostAssociated alias, bound through the frame dummy argument;
        // and no declaration of a host calls one of its internal procedures
        // that takes the frame, which is bound only when its body starts;
        // and no FrameAddress remains.
        // These rules also hold after every later pass: the pass manager
        // sets this option once the pass has run, and the verifier applies
        // them by itself to ASR that declares a frame type, such as `.asr`
        // input, since only the pass makes one.
        bool nested_vars = false;
    };

    // Verifies that ASR is correctly constructed and contains valid Fortran
    // code and passes all our requirements on ASR, such as:
    //
    //   * All types and kinds are correctly inferred and implicit casting
    //     nodes are correctly inserted in expressions
    //   * Types match for function / subroutine calls
    //   * All symbols in the Symbol Table correctly link back to it or the
    //     parent table.
    //   * All Fortran rules will be checked eventually, such as:
    //     * Initializer expression only uses intrinsic functions
    //     * Any function used in array dimension declaration is pure
    //     * Pure function only calls pure functions
    //     * ...
    //
    // This should not replace correct semantic checking in ast2asr. This is
    // only meant as a tool for LCompilers developers to check there are no bugs
    // in LCompilers code that constructs ASR and that some requirement was not
    // accidentally broken.
    //   This should not be called in Release mode for performance reasons, but
    // it should be called in our tests to ensure ast2asr, deserialization, all
    // the ASR passes and any other code that constructs ASR does not have
    // bugs.
    //   Any code that takes ASR as an argument can assume that it is verified.
    // Such as the LLVM, C++ backend, or any ASR pass, or pickle.

    // The function will raise an exception if there is an error. Otherwise
    // it will return true. It can be used in Debug mode only as:
    //
    //   LCOMPILERS_ASSERT(asr_verify(*asr));
    //
    bool asr_verify(const ASR::TranslationUnit_t &unit,
        const ASRVerifyOptions &options,
        diag::Diagnostics &diagnostics);

    bool asr_verify(const ASR::TranslationUnit_t &unit,
        bool check_external, diag::Diagnostics &diagnostics);

    // The interface that a separate module procedure `name` of a submodule
    // was declared with, searched up the chain of the ancestor modules that
    // `parent_module` starts, or nullptr. asr_verify requires the procedure
    // to conform to it.
    ASR::Function_t* declared_module_interface(SymbolTable *tu_scope,
        const char *parent_module, const std::string &name);

} // namespace LCompilers

#endif // LFORTRAN_ASR_VERIFY_H
