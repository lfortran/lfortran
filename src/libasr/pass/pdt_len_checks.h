#ifndef LIBASR_PASS_PDT_LEN_CHECKS_H
#define LIBASR_PASS_PDT_LEN_CHECKS_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    // Inserts the run-time checks (RuntimeCheck) that the length type
    // parameters of derived-type objects agree where the standard requires
    // it, and the ALLOCATE error condition of a length that differs from the
    // declared one (F2023 9.7.1.2).
    void pass_pdt_len_checks(Allocator &al, ASR::TranslationUnit_t &unit,
                             const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_PDT_LEN_CHECKS_H
