#define MINIMP3_NO_SIMD
#define MINIMP3_FLOAT_OUTPUT
#define MINIMP3_IMPLEMENTATION
#define mp3dec_init reference_float_init
#define mp3dec_decode_frame reference_float_decode_frame
#include "minimp3/minimp3.h"
