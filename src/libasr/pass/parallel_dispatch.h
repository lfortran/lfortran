#ifndef LIBASR_PASS_PARALLEL_DISPATCH_H
#define LIBASR_PASS_PARALLEL_DISPATCH_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_parallel_dispatch(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // The target a loop falls back to once the device has declined it.
    ASR::exec_targetType host_exec_target(const PassOptions &pass_options);

    // Unwraps every parallel loop assigned to run serially (`ExecSerial`)
    // into the loop it runs. Its locality clauses have no effect: running
    // the iterations in order on the variables themselves is a valid
    // execution of the loop.
    void parallel_unwrap_serial_loops(Allocator &al,
        ASR::TranslationUnit_t &unit);

} // namespace LCompilers

#endif // LIBASR_PASS_PARALLEL_DISPATCH_H
