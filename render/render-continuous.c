//
// Copyright (C) 2026 EssenMoon
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.

/*
 * Continuous vertical page-strip support for EmuReader.
 *
 * The layout is a single vertical column.  It deliberately models page
 * geometry independently of EmuReader's existing single-page cache, while
 * the strip itself is composed from the same cached, themed page images.
 * A small window of up to three pages around the current page is enough
 * to show a page boundary while keeping memory bounded.
 */

#include "render-core.h"
#include "elisp-helpers.h"
#include "mupdf-helpers.h"
#include "render-threads.h"

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static double
window_body_height_pixels (emacs_env *env);

static bool
load_page_bounds (DocState *doc_state, fz_context *ctx, DocPage *dp)
{
  if (!doc_state || !ctx || !dp)
    return false;

  pthread_mutex_lock (&dp->mutex);
  if (dp->bounds_loaded)
    {
      pthread_mutex_unlock (&dp->mutex);
      return true;
    }

  pthread_mutex_lock (&doc_state->doc_mutex);
  fz_page *page = NULL;
  bool ok = false;
  fz_var (page);
  fz_try (ctx)
    {
      page = fz_load_page (ctx, doc_state->doc, dp->page_num);
      dp->bbox = fz_bound_page (ctx, page);
      dp->bounds_loaded = true;
      atomic_fetch_add (&doc_state->bounds_loaded_count, 1);
      ok = true;
    }
  fz_always (ctx)
    {
      if (page)
        fz_drop_page (ctx, page);
    }
  fz_catch (ctx)
    {
      ok = false;
    }

  pthread_mutex_unlock (&doc_state->doc_mutex);
  pthread_mutex_unlock (&dp->mutex);
  return ok;
}

void
free_continuous_layout (EmacsWinState *win_state)
{
  if (!win_state)
    return;
  free (win_state->continuous_page_tops);
  free (win_state->continuous_page_heights);
  free (win_state->continuous_page_widths);
  win_state->continuous_page_tops = NULL;
  win_state->continuous_page_heights = NULL;
  win_state->continuous_page_widths = NULL;
  win_state->continuous_layout_valid = false;
  win_state->continuous_strip_count = 0;
  win_state->continuous_strip_width = 0;
  win_state->continuous_strip_height = 0;
}

static void
page_image_size (EmacsWinState *win_state, DocPage *dp, int *width, int *height)
{
  fz_matrix ctm = fz_transform_page (dp->bbox, win_state->resolution,
                                     (float) win_state->rotate);
  fz_rect rect = fz_transform_rect (dp->bbox, ctm);
  fz_irect bbox = fz_round_rect (rect);
  int w = bbox.x1 - bbox.x0;
  int h = bbox.y1 - bbox.y0;
  float frame_scale = win_state->doc_state->frame_scale;

  if (frame_scale <= 0.0f)
    frame_scale = 1.0f;
  w = (int) (w / frame_scale);
  h = (int) (h / frame_scale);
  if (w < 1)
    w = 1;
  if (h < 1)
    h = 1;
  *width = w;
  *height = h;
}

int
continuous_ensure_layout (DocState *doc_state, EmacsWinState *win_state)
{
  if (!doc_state || !win_state || !win_state->continuous)
    return 0;
  if (doc_state->pagecount <= 0 || !doc_state->doc_pages)
    return 0;

  if (win_state->continuous_layout_valid
      && win_state->continuous_layout_resolution == win_state->resolution
      && win_state->continuous_layout_rotate == win_state->rotate
      && win_state->continuous_layout_frame_scale
           == doc_state->frame_scale)
    return 1;

  free_continuous_layout (win_state);

  int pagecount = doc_state->pagecount;
  if (atomic_load (&doc_state->bounds_loaded_count) < pagecount)
    {
      fz_context *ctx = fz_clone_context (doc_state->ctx);
      if (!ctx)
        return 0;
      for (int i = 0; i < pagecount; ++i)
        {
          if (!load_page_bounds (doc_state, ctx,
                                 &doc_state->doc_pages[i]))
            {
              fz_drop_context (ctx);
              return 0;
            }
        }
      fz_drop_context (ctx);
    }
  if (atomic_load (&doc_state->bounds_loaded_count) < pagecount)
    return 0;

  win_state->continuous_page_tops
      = calloc ((size_t) pagecount + 1, sizeof (int));
  win_state->continuous_page_heights
      = calloc ((size_t) pagecount, sizeof (int));
  win_state->continuous_page_widths
      = calloc ((size_t) pagecount, sizeof (int));
  if (!win_state->continuous_page_tops
      || !win_state->continuous_page_heights
      || !win_state->continuous_page_widths)
    {
      free_continuous_layout (win_state);
      return 0;
    }

  int top = 0;
  for (int i = 0; i < pagecount; ++i)
    {
      int width = 1;
      int height = 1;
      page_image_size (win_state, &doc_state->doc_pages[i], &width, &height);
      if (width <= 0 || height <= 0
          || top > INT32_MAX - height)
        {
          free_continuous_layout (win_state);
          return 0;
        }
      win_state->continuous_page_widths[i] = width;
      win_state->continuous_page_heights[i] = height;
      win_state->continuous_page_tops[i] = top;
      top += height;
    }
  win_state->continuous_page_tops[pagecount] = top;

  win_state->continuous_layout_resolution = win_state->resolution;
  win_state->continuous_layout_rotate = win_state->rotate;
  win_state->continuous_layout_frame_scale = doc_state->frame_scale;
  win_state->continuous_layout_valid = true;
  return 1;
}

static CachedPage *
find_cached_page (EmacsWinState *win_state, int page)
{
  for (int i = 0; i < MAX_CACHE_SIZE; ++i)
    {
      CachedPage *cp = win_state->cache_window[i];
      if (cp && cp->page_num == page)
        return cp;
    }
  return NULL;
}

static int
strip_page_index (const EmacsWinState *win_state, int page)
{
  for (int i = 0; i < win_state->continuous_strip_count; ++i)
    if (win_state->continuous_strip_pages[i] == page)
      return i;
  return -1;
}

static bool
pnm_pixel_offset (const unsigned char *data, size_t size, size_t *offset,
                  int *width, int *height, int *components)
{
  if (!data || size < 4 || data[0] != 'P'
      || (data[1] != '5' && data[1] != '6'))
    return false;

  *components = data[1] == '6' ? 3 : 1;
  size_t pos = 2;
  int values[3] = { 0, 0, 0 };
  for (int n = 0; n < 3; ++n)
    {
      while (pos < size
             && (data[pos] == ' ' || data[pos] == '\n'
                 || data[pos] == '\r' || data[pos] == '\t'))
        ++pos;
      if (pos >= size || data[pos] < '0' || data[pos] > '9')
        return false;
      int value = 0;
      while (pos < size && data[pos] >= '0' && data[pos] <= '9')
        {
          value = value * 10 + (data[pos] - '0');
          ++pos;
          if (value > 1000000)
            return false;
        }
      values[n] = value;
    }

  if (values[0] <= 0 || values[1] <= 0 || values[2] != 255)
    return false;
  if (pos >= size || (data[pos] != ' ' && data[pos] != '\n'
                      && data[pos] != '\r' && data[pos] != '\t'))
    return false;
  ++pos;

  if (width)
    *width = values[0];
  if (height)
    *height = values[1];
  if (offset)
    *offset = pos;
  return true;
}

bool
display_continuous_window (emacs_env *env, EmacsWinState *win_state,
                          emacs_value overlay)
{
  if (!env || !win_state || !win_state->continuous)
    return false;
  DocState *doc_state = win_state->doc_state;
  if (!doc_state || doc_state->pagecount <= 0
      || !continuous_ensure_layout (doc_state, win_state))
    return false;

  int current = win_state->current_page_number;
  if (current < 0)
    current = 0;
  if (current >= doc_state->pagecount)
    current = doc_state->pagecount - 1;
  win_state->current_page_number = current;

  int first = current > 0 ? current - 1 : 0;
  int last = current + 1 < doc_state->pagecount
                 ? current + 1
                 : doc_state->pagecount - 1;
  int count = last - first + 1;
  if (count < 1 || count > 3)
    return false;

  CachedPage *pages[3] = { NULL, NULL, NULL };
  for (int i = 0; i < count; ++i)
    {
      CachedPage *cp = find_cached_page (win_state, first + i);
      if (!cp || !wait_for_cached_page (cp))
        return false;
      pages[i] = cp;
    }

  int strip_width = 0;
  int strip_height = 0;
  int widths[3] = { 0, 0, 0 };
  int heights[3] = { 0, 0, 0 };
  int offsets[4] = { 0, 0, 0, 0 };
  for (int i = 0; i < count; ++i)
    {
      widths[i] = pages[i]->imgw;
      heights[i] = pages[i]->imgh;
      if (widths[i] <= 0 || heights[i] <= 0)
        return false;
      if (widths[i] > strip_width)
        strip_width = widths[i];
      offsets[i] = strip_height;
      strip_height += heights[i];
    }
  offsets[count] = strip_height;
  if (strip_width <= 0 || strip_height <= 0)
    return false;

  size_t pixels_size = (size_t) strip_width * (size_t) strip_height * 3u;
  char header[64];
  int header_size = snprintf (header, sizeof header, "P6\n%d %d\n255\n",
                              strip_width, strip_height);
  if (header_size <= 0 || (size_t) header_size >= sizeof header)
    return false;

  unsigned char *combined
      = malloc ((size_t) header_size + pixels_size);
  if (!combined)
    return false;
  memcpy (combined, header, (size_t) header_size);

  unsigned char bg[3] = { 255, 255, 255 };
  if (win_state->theme_enabled)
    {
      for (int k = 0; k < 3; ++k)
        bg[k] = (unsigned char) (win_state->theme_bg[k] * 255.0f + 0.5f);
    }
  else if (doc_state->invert)
    bg[0] = bg[1] = bg[2] = 0;

  unsigned char *pixels = combined + header_size;
  for (size_t i = 0; i < (size_t) strip_width * strip_height; ++i)
    {
      pixels[i * 3] = bg[0];
      pixels[i * 3 + 1] = bg[1];
      pixels[i * 3 + 2] = bg[2];
    }

  bool ok = true;
  for (int i = 0; i < count && ok; ++i)
    {
      CachedPage *cp = pages[i];
      size_t data_offset = 0;
      int pnm_width = 0;
      int pnm_height = 0;
      int components = 0;
      if (!pnm_pixel_offset ((unsigned char *) cp->img_data, cp->img_size,
                             &data_offset, &pnm_width, &pnm_height,
                             &components)
          || components != 3 || pnm_width != cp->imgw
          || pnm_height != cp->imgh
          || data_offset + (size_t) cp->imgw * cp->imgh * 3u > cp->img_size)
        {
          ok = false;
          break;
        }

      int left = (strip_width - cp->imgw) / 2;
      for (int row = 0; row < cp->imgh; ++row)
        {
          unsigned char *dst = pixels
              + ((size_t) (offsets[i] + row) * (size_t) strip_width
                 + (size_t) left)
                    * 3u;
          const unsigned char *src
              = (unsigned char *) cp->img_data + data_offset
                + (size_t) row * (size_t) cp->imgw * 3u;
          memcpy (dst, src, (size_t) cp->imgw * 3u);
        }
    }
  if (!ok)
    {
      free (combined);
      return false;
    }

  win_state->continuous_strip_first = first;
  win_state->continuous_strip_count = count;
  for (int i = 0; i < count; ++i)
    {
      win_state->continuous_strip_pages[i] = first + i;
      win_state->continuous_strip_offsets[i] = offsets[i];
      win_state->continuous_strip_heights[i] = heights[i];
      win_state->continuous_strip_widths[i] = widths[i];
    }
  win_state->continuous_strip_offsets[count] = strip_height;
  win_state->continuous_strip_width = strip_width;
  win_state->continuous_strip_height = strip_height;
  win_state->continuous_window_height = (int) window_body_height_pixels (env);

  display_img_to_overlay (env, strip_width, strip_height,
                          (char *) combined,
                          (size_t) header_size + pixels_size, overlay);
  free (combined);
  return true;
}

static double
window_metric (emacs_env *env, const char *function, double fallback)
{
  emacs_value window = EMACS_CURR_WIN;
  emacs_value pixel = EMACS_T;
  emacs_value args[2] = { window, pixel };
  emacs_value value
      = env->funcall (env, env->intern (env, (char *) function), 2, args);
  if (env->is_not_nil (env, value))
    {
      emacs_value as_float
          = env->funcall (env, env->intern (env, "float"), 1, &value);
      return env->extract_float (env, as_float);
    }
  return fallback;
}

static double
window_vscroll_pixels (emacs_env *env)
{
  return window_metric (env, "window-vscroll", 0.0);
}

static double
window_body_height_pixels (emacs_env *env)
{
  return window_metric (env, "window-body-height", 1.0);
}

static void
set_window_vscroll_pixels (emacs_env *env, double vscroll)
{
  emacs_value window = EMACS_CURR_WIN;
  emacs_value pixel = EMACS_T;
  int value = (int) (vscroll + (vscroll >= 0 ? 0.5 : -0.5));
  emacs_value args[3] = { window, env->make_integer (env, value), pixel };
  env->funcall (env, env->intern (env, "set-window-vscroll"), 3, args);
}

static double
strip_top_absolute (EmacsWinState *win_state)
{
  return (double) win_state->continuous_page_tops
      [win_state->continuous_strip_first];
}

void
continuous_center_current_page (emacs_env *env, EmacsWinState *win_state)
{
  if (!env || !win_state || !win_state->continuous
      || win_state->continuous_strip_count <= 0)
    return;
  int index = strip_page_index (win_state, win_state->current_page_number);
  if (index < 0)
    return;
  double height = window_body_height_pixels (env);
  double center = win_state->continuous_strip_offsets[index]
      + win_state->continuous_strip_heights[index] / 2.0;
  double vscroll = center - height / 2.0;
  double max_vscroll = win_state->continuous_strip_height - height;
  if (vscroll < 0)
    vscroll = 0;
  if (vscroll > max_vscroll)
    vscroll = max_vscroll > 0 ? max_vscroll : 0;
  set_window_vscroll_pixels (env, vscroll);
}

void
continuous_capture_anchor (emacs_env *env, EmacsWinState *win_state,
                           int *page_out, float *anchor_out)
{
  int page = win_state ? win_state->current_page_number : 0;
  float anchor = 0.5f;
  if (win_state && win_state->continuous
      && win_state->continuous_strip_count > 0)
    {
      int index = strip_page_index (win_state, page);
      if (index >= 0)
        {
          double height = win_state->continuous_window_height > 0
              ? win_state->continuous_window_height
              : window_body_height_pixels (env);
          double center = window_vscroll_pixels (env) + height / 2.0;
          double page_top = win_state->continuous_strip_offsets[index];
          double page_height = win_state->continuous_strip_heights[index];
          anchor = (float) ((center - page_top) / page_height);
          if (anchor < 0.0f)
            anchor = 0.0f;
          if (anchor > 1.0f)
            anchor = 1.0f;
        }
    }
  if (page_out)
    *page_out = page;
  if (anchor_out)
    *anchor_out = anchor;
}

void
continuous_restore_anchor (emacs_env *env, EmacsWinState *win_state,
                           int page, float anchor)
{
  if (!env || !win_state || !win_state->continuous
      || win_state->continuous_strip_count <= 0)
    return;
  int index = strip_page_index (win_state, page);
  if (index < 0)
    return;
  double height = window_body_height_pixels (env);
  double center = win_state->continuous_strip_offsets[index]
      + anchor * win_state->continuous_strip_heights[index];
  double vscroll = center - height / 2.0;
  double max_vscroll = win_state->continuous_strip_height - height;
  if (vscroll < 0)
    vscroll = 0;
  if (vscroll > max_vscroll)
    vscroll = max_vscroll > 0 ? max_vscroll : 0;
  set_window_vscroll_pixels (env, vscroll);
}

static int
page_at_y (EmacsWinState *win_state, double y)
{
  int pagecount = win_state->doc_state->pagecount;
  int lo = 0;
  int hi = pagecount - 1;
  while (lo <= hi)
    {
      int mid = lo + (hi - lo) / 2;
      int top = win_state->continuous_page_tops[mid];
      int bottom = win_state->continuous_page_tops[mid + 1];
      if (y < top)
        hi = mid - 1;
      else if (y >= bottom)
        lo = mid + 1;
      else
        return mid;
    }
  return lo < 0 ? 0 : (lo >= pagecount ? pagecount - 1 : lo);
}

emacs_value
emacs_set_window_continuous (emacs_env *env, ptrdiff_t nargs,
                             emacs_value *args, void *data)
{
  (void) nargs;
  (void) data;

  DocState *doc_state = NULL;
  EmacsWinState *win_state = NULL;
  emacs_value overlay = EMACS_NIL;
  if (!get_emureader_current_state (env, &doc_state, &win_state, &overlay))
    return EMACS_NIL;

  int enabled = env->extract_integer (env, args[0]) != 0;
  if (win_state->continuous == enabled)
    return EMACS_T;

  if (enabled)
    {
      win_state->continuous = true;
      if (!continuous_ensure_layout (doc_state, win_state))
        {
          win_state->continuous = false;
          return EMACS_NIL;
        }
      double old_vscroll = window_vscroll_pixels (env);
      if (!display_continuous_window (env, win_state, overlay))
        {
          win_state->continuous = false;
          return EMACS_NIL;
        }
      int index = strip_page_index (win_state,
                                    win_state->current_page_number);
      if (index >= 0)
        {
          double height = window_body_height_pixels (env);
          double vscroll = old_vscroll
              + win_state->continuous_strip_offsets[index];
          double max_vscroll = win_state->continuous_strip_height - height;
          if (vscroll < 0)
            vscroll = 0;
          if (vscroll > max_vscroll)
            vscroll = max_vscroll > 0 ? max_vscroll : 0;
          set_window_vscroll_pixels (env, vscroll);
        }
      set_current_page_number (env, win_state->current_page_number);
      return EMACS_T;
    }

  int page = win_state->current_page_number;
  float anchor = 0.5f;
  continuous_capture_anchor (env, win_state, &page, &anchor);

  CachedPage *cp = find_cached_page (win_state, win_state->current_page_number);
  if (!cp)
    return EMACS_NIL;
  if (!wait_for_cached_page (cp))
    return EMACS_NIL;
  int image_height = cp->imgh;
  win_state->continuous = false;
  if (!display_cached_page (env, cp, overlay))
    return EMACS_NIL;

  free_continuous_layout (win_state);
  double height = window_body_height_pixels (env);
  double vscroll = anchor * image_height - height / 2.0;
  double max_vscroll = image_height - height;
  if (vscroll < 0)
    vscroll = 0;
  if (vscroll > max_vscroll)
    vscroll = max_vscroll > 0 ? max_vscroll : 0;
  set_window_vscroll_pixels (env, vscroll);
  set_current_page_number (env, win_state->current_page_number);
  return EMACS_T;
}

emacs_value
emacs_continuous_sync (emacs_env *env, ptrdiff_t nargs, emacs_value *args,
                       void *data)
{
  (void) nargs;
  (void) args;
  (void) data;

  DocState *doc_state = NULL;
  EmacsWinState *win_state = NULL;
  emacs_value overlay = EMACS_NIL;
  if (!get_emureader_current_state (env, &doc_state, &win_state, &overlay))
    return EMACS_NIL;
  if (!win_state->continuous || win_state->continuous_strip_count <= 0)
    return EMACS_NIL;
  if (!continuous_ensure_layout (doc_state, win_state))
    return EMACS_NIL;

  double height = window_body_height_pixels (env);
  double center
      = strip_top_absolute (win_state) + window_vscroll_pixels (env)
        + height / 2.0;
  int page = page_at_y (win_state, center);
  if (page == win_state->current_page_number)
    return EMACS_NIL;

  build_cache_window (doc_state, win_state, page);
  if (!display_continuous_window (env, win_state, overlay))
    return EMACS_NIL;

  double vscroll = center - height / 2.0
      - win_state->continuous_page_tops[win_state->continuous_strip_first];
  double max_vscroll = win_state->continuous_strip_height - height;
  if (vscroll < 0)
    vscroll = 0;
  if (vscroll > max_vscroll)
    vscroll = max_vscroll > 0 ? max_vscroll : 0;
  set_window_vscroll_pixels (env, vscroll);
  set_current_page_number (env, page);
  return EMACS_T;
}

emacs_value
emacs_continuous_refresh (emacs_env *env, ptrdiff_t nargs,
                          emacs_value *args, void *data)
{
  (void) nargs;
  (void) args;
  (void) data;

  DocState *doc_state = NULL;
  EmacsWinState *win_state = NULL;
  emacs_value overlay = EMACS_NIL;
  if (!get_emureader_current_state (env, &doc_state, &win_state, &overlay))
    return EMACS_NIL;
  if (!win_state->continuous || win_state->continuous_strip_count <= 0)
    return EMACS_NIL;
  if (!continuous_ensure_layout (doc_state, win_state))
    return EMACS_NIL;

  double new_height = window_body_height_pixels (env);
  double old_height = win_state->continuous_window_height > 0
      ? win_state->continuous_window_height : new_height;
  double center
      = strip_top_absolute (win_state) + window_vscroll_pixels (env)
        + old_height / 2.0;
  int page = page_at_y (win_state, center);
  if (page != win_state->current_page_number)
    {
      build_cache_window (doc_state, win_state, page);
      if (!display_continuous_window (env, win_state, overlay))
        return EMACS_NIL;
    }

  double vscroll = center - new_height / 2.0
      - win_state->continuous_page_tops[win_state->continuous_strip_first];
  double max_vscroll = win_state->continuous_strip_height - new_height;
  if (vscroll < 0)
    vscroll = 0;
  if (vscroll > max_vscroll)
    vscroll = max_vscroll > 0 ? max_vscroll : 0;
  set_window_vscroll_pixels (env, vscroll);
  win_state->continuous_window_height = (int) new_height;
  set_current_page_number (env, page);
  return EMACS_T;
}

emacs_value
emacs_continuous_page_info (emacs_env *env, ptrdiff_t nargs,
                            emacs_value *args, void *data)
{
  (void) nargs;
  (void) args;
  (void) data;

  DocState *doc_state = NULL;
  EmacsWinState *win_state = NULL;
  emacs_value overlay = EMACS_NIL;
  if (!get_emureader_current_state (env, &doc_state, &win_state, &overlay))
    return EMACS_NIL;
  (void) doc_state;
  if (!win_state->continuous || win_state->continuous_strip_count <= 0)
    return EMACS_NIL;
  int index = strip_page_index (win_state, win_state->current_page_number);
  if (index < 0)
    return EMACS_NIL;

  int width = win_state->continuous_strip_widths[index];
  int page_height = win_state->continuous_strip_heights[index];
  int offset_x = (win_state->continuous_strip_width - width) / 2;
  int offset_y = win_state->continuous_strip_offsets[index];
  emacs_value values[8] = {
    env->make_integer (env, width),
    env->make_integer (env, page_height),
    env->make_integer (env, offset_x),
    env->make_integer (env, offset_y),
    env->make_integer (env, win_state->continuous_strip_width),
    env->make_integer (env, win_state->continuous_strip_height),
    env->make_integer (env, win_state->continuous_strip_first),
    env->make_integer (env, win_state->continuous_strip_count),
  };
  return env->funcall (env, env->intern (env, "list"), 8, values);
}
