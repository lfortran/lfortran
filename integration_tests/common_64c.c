#include <stdint.h>

extern int32_t blk64_;
extern int32_t __BLNK__;
extern int32_t bindc_blk64;
extern int32_t MyBlk64;
extern int32_t empty_bindc64_;

int32_t c64_get_blk(void) { return blk64_; }
void c64_set_blk(int32_t v) { blk64_ = v; }

int32_t c64_get_blnk(void) { return __BLNK__; }
void c64_set_blnk(int32_t v) { __BLNK__ = v; }

int32_t c64_get_bindc(void) { return bindc_blk64; }
int32_t c64_get_named_bindc(void) { return MyBlk64; }
int32_t c64_get_empty_bindc(void) { return empty_bindc64_; }
