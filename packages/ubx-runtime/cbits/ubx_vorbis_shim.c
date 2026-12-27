#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <vorbis/vorbisfile.h>

typedef struct {
  const uint8_t *data;
  size_t len;
  size_t pos;
} MemOgg;

static size_t mem_read(void *ptr, size_t size, size_t nmemb, void *ds) {
  MemOgg *m = (MemOgg *)ds;
  if (size == 0 || m->pos >= m->len) return 0;
  size_t avail = (m->len - m->pos) / size;
  size_t n = nmemb < avail ? nmemb : avail;
  size_t bytes = n * size;
  memcpy(ptr, m->data + m->pos, bytes);
  m->pos += bytes;
  return n;
}

static int mem_seek(void *ds, ogg_int64_t offset, int whence) {
  MemOgg *m = (MemOgg *)ds;
  int64_t next = 0;
  if (whence == SEEK_SET) next = offset;
  else if (whence == SEEK_CUR) next = (int64_t)m->pos + offset;
  else if (whence == SEEK_END) next = (int64_t)m->len + offset;
  else return -1;
  if (next < 0 || (size_t)next > m->len) return -1;
  m->pos = (size_t)next;
  return 0;
}

static long mem_tell(void *ds) {
  return (long)((MemOgg *)ds)->pos;
}

/* Decodes up to max_samples mono float32 frames from an in-memory Ogg Vorbis buffer.
   Returns decoded frame count, or negative value on error. */
int ubx_vorbis_decode_mono_f32(
    const uint8_t *ogg_data,
    int ogg_len,
    float *out_mono,
    int max_samples,
    int *out_sample_rate) {
  if (!ogg_data || ogg_len <= 0 || !out_mono || max_samples <= 0) return -1;
  MemOgg mem = { ogg_data, (size_t)ogg_len, 0 };
  ov_callbacks cb = { mem_read, mem_seek, NULL, mem_tell };
  OggVorbis_File vf;
  if (ov_open_callbacks(&mem, &vf, NULL, 0, cb) != 0) return -2;

  vorbis_info *vi = ov_info(&vf, -1);
  if (!vi || vi->channels <= 0) {
    ov_clear(&vf);
    return -3;
  }
  if (out_sample_rate) *out_sample_rate = (int)vi->rate;

  int channels = vi->channels;
  int16_t buf[2048];
  int frames_written = 0;
  int bitstream = 0;
  while (frames_written < max_samples) {
    long nbytes = ov_read(&vf, (char *)buf, (int)sizeof(buf), 0, 2, 1, &bitstream);
    if (nbytes <= 0) break;
    int total_s = (int)(nbytes / 2);
    int frames = total_s / channels;
    for (int f = 0; f < frames && frames_written < max_samples; ++f) {
      float acc = 0.0f;
      for (int c = 0; c < channels; ++c) {
        acc += (float)buf[f * channels + c] / 32768.0f;
      }
      out_mono[frames_written++] = acc / (float)channels;
    }
  }
  ov_clear(&vf);
  return frames_written;
}
