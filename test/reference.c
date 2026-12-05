#define MINIMP3_NO_SIMD
#define MINIMP3_IMPLEMENTATION
#include "minimp3/minimp3_ex.h"

mp3dec_t *reference_new(void) { return calloc(1, sizeof(mp3dec_t)); }
void reference_free(void *p) { free(p); }

typedef struct {
    mp3dec_ex_t dec;
    mp3dec_io_t io;
    const uint8_t *data;
    size_t size, pos;
} reference_stream;

static size_t read_input(void *buf, size_t size, void *user)
{
    reference_stream *s = user;
    size_t n = MINIMP3_MIN(size, s->size - s->pos);
    memcpy(buf, s->data + s->pos, n);
    s->pos += n;
    return n;
}

static int seek_input(uint64_t pos, void *user)
{
    reference_stream *s = user;
    if (pos > s->size) return -1;
    s->pos = (size_t)pos;
    return 0;
}

static void init_input(reference_stream *s, const uint8_t *data, size_t size)
{
    s->data = data;
    s->size = size;
    s->pos = 0;
    s->io = (mp3dec_io_t){ read_input, s, seek_input, s };
}

reference_stream *reference_stream_new(void) { return calloc(1, sizeof(reference_stream)); }
int reference_stream_open(reference_stream *s, const uint8_t *data, size_t size, int flags, int callback)
{
    if (!callback) return mp3dec_ex_open_buf(&s->dec, data, size, flags);
    init_input(s, data, size);
    return mp3dec_ex_open_cb(&s->dec, &s->io, flags);
}
void reference_stream_free(reference_stream *s) { mp3dec_ex_close(&s->dec); free(s); }
uint64_t reference_stream_samples(reference_stream *s) { return s->dec.samples; }
int reference_stream_error(reference_stream *s) { return s->dec.last_error; }
int reference_stream_seek(reference_stream *s, uint64_t position) { return mp3dec_ex_seek(&s->dec, position); }
size_t reference_stream_read(reference_stream *s, int16_t *out, size_t samples) { return mp3dec_ex_read(&s->dec, out, samples); }

int reference_load_cb(mp3dec_t *dec, const uint8_t *data, size_t size, mp3dec_file_info_t *info)
{
    reference_stream s;
    uint8_t buf[MINIMP3_IO_SIZE];
    init_input(&s, data, size);
    return mp3dec_load_cb(dec, &s.io, buf, sizeof(buf), info, NULL, NULL);
}

int reference_iterate_cb(const uint8_t *data, size_t size, MP3D_ITERATE_CB cb)
{
    reference_stream s;
    uint8_t buf[MINIMP3_IO_SIZE];
    init_input(&s, data, size);
    return mp3dec_iterate_cb(&s.io, buf, sizeof(buf), cb, NULL);
}

int reference_detect_cb(const uint8_t *data, size_t size)
{
    reference_stream s;
    uint8_t buf[MINIMP3_IO_SIZE];
    init_input(&s, data, size);
    return mp3dec_detect_cb(&s.io, buf, sizeof(buf));
}
