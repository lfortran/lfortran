#ifndef LIBASR_PASS_RUNTIME_CHECK_H
#define LIBASR_PASS_RUNTIME_CHECK_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

void pass_runtime_check(Allocator &al, ASR::TranslationUnit_t &unit,
                        const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_RUNTIME_CHECK_H
