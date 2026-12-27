#include <ft2build.h>
#include FT_FREETYPE_H
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Rasterizes one Unicode codepoint from an in-memory TTF/TTC buffer using 4x
   supersampling downsampled to an 8-bit bitmap with an S-curve contrast LUT.
   Returns 0 on success. */
int ubx_ft_rasterize_glyph_4x(
    const uint8_t *font_data,
    int font_len,
    int face_index,
    uint32_t codepoint,
    int pixel_height,
    int out_max_w,
    int out_max_h,
    uint8_t *out_alpha,
    int *out_w,
    int *out_h,
    int *out_bearing_x,
    int *out_bearing_y,
    int *out_advance) {
  if (!font_data || font_len <= 0 || !out_alpha || pixel_height <= 0) return -1;

  FT_Library lib = NULL;
  if (FT_Init_FreeType(&lib) != 0) return -2;

  FT_Face face = NULL;
  if (FT_New_Memory_Face(lib, (const FT_Byte *)font_data, (FT_Long)font_len, (FT_Long)face_index, &face) != 0) {
    FT_Done_FreeType(lib);
    return -3;
  }

  const int ss = 4;
  if (FT_Set_Pixel_Sizes(face, 0, (FT_UInt)(pixel_height * ss)) != 0) {
    FT_Done_Face(face);
    FT_Done_FreeType(lib);
    return -4;
  }

  if (FT_Load_Char(face, (FT_ULong)codepoint, FT_LOAD_RENDER) != 0) {
    FT_Done_Face(face);
    FT_Done_FreeType(lib);
    return -5;
  }

  FT_GlyphSlot g = face->glyph;
  int sw = (int)g->bitmap.width;
  int sh = (int)g->bitmap.rows;
  int dw = (sw + ss - 1) / ss;
  int dh = (sh + ss - 1) / ss;
  if (dw > out_max_w) dw = out_max_w;
  if (dh > out_max_h) dh = out_max_h;

  for (int y = 0; y < dh; ++y) {
    for (int x = 0; x < dw; ++x) {
      int sum = 0;
      for (int sy = 0; sy < ss; ++sy) {
        int py = y * ss + sy;
        if (py >= sh) continue;
        const uint8_t *row = g->bitmap.buffer + py * abs(g->bitmap.pitch);
        for (int sx = 0; sx < ss; ++sx) {
          int px = x * ss + sx;
          if (px < sw) sum += row[px];
        }
      }
      float t = (float)sum / (float)(ss * ss * 255);
      /* S-curve gamma LUT for crisp CJK/Latin strokes at small broadcast HUD sizes. */
      float scurve = t * t * (3.0f - 2.0f * t);
      float v = 0.35f * t + 0.65f * scurve;
      int iv = (int)(v * 255.0f + 0.5f);
      if (iv < 0) iv = 0;
      if (iv > 255) iv = 255;
      out_alpha[y * out_max_w + x] = (uint8_t)iv;
    }
  }

  if (out_w) *out_w = dw;
  if (out_h) *out_h = dh;
  if (out_bearing_x) *out_bearing_x = (int)(g->bitmap_left / ss);
  if (out_bearing_y) *out_bearing_y = (int)(g->bitmap_top / ss);
  if (out_advance) *out_advance = (int)((g->advance.x >> 6) / ss);

  FT_Done_Face(face);
  FT_Done_FreeType(lib);
  return 0;
}
