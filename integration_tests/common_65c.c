#include <stdint.h>

extern int32_t blk65_;
extern int32_t __BLNK__;

int32_t c65_get_blk(void) { return blk65_; }
void c65_set_blk(int32_t v) { blk65_ = v; }
int32_t c65_get_blnk(void) { return __BLNK__; }
