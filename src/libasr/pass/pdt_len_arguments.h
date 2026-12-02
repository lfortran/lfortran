#ifndef LIBASR_PASS_PDT_LEN_ARGUMENTS_H
#define LIBASR_PASS_PDT_LEN_ARGUMENTS_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_pdt_len_arguments(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_PDT_LEN_ARGUMENTS_H
