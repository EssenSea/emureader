//
// Copyright (C) 2025-2026 Free Software Foundation, Inc.

// Author: Divya Ranjan Pattanaik <divya@dialetheia.xyz>

//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//
// The hue/lightness color mapping in this file is adapted from
// Zathura's zathura/render.c (SPDX-License-Identifier: Zlib).
// See LICENSES/Zlib.txt for the full notice.

#include "render-theme.h"
#include "elisp-helpers.h"
#include "render-core.h"
#include "render-threads.h"

#include <float.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* Theme flags shared with `emureader-theme.el'.  Keep these values in
   sync with the Lisp side. */
enum
{
	EMUREADER_THEME_ENABLED = 1 << 0,
	EMUREADER_THEME_KEEP_HUE = 1 << 1,
	EMUREADER_THEME_ADJUST_LIGHTNESS = 1 << 2
};

enum
{
	EMUREADER_IMAGE_MAP = 0,
	EMUREADER_IMAGE_PRESERVE = 1,
	EMUREADER_IMAGE_AUTO = 2
};

typedef struct
{
	int x0;
	int y0;
	int x1;
	int y1;
} ThemePixelBox;

/* Emacs' `color-name-to-rgb' uses these sRGB luma weights when we
   port the Zathura recolor algorithm.  They sum to one. */
static const double theme_weights[3] = { 0.30, 0.59, 0.11 };

static double
theme_clamp (double value)
{
	return value < 0.0 ? 0.0 : (value > 1.0 ? 1.0 : value);
}

/* Maximum possible saturation for a hue at lightness l in the
   interval [l1, l2], forcing the result to zero at both ends.
   Adapted from Zathura's recolor-slow implementation (zlib license). */
static double
theme_colorumax (const double h[3], double l, double l1, double l2)
{
	if (fabs (h[0]) <= DBL_EPSILON
	    && fabs (h[1]) <= DBL_EPSILON
	    && fabs (h[2]) <= DBL_EPSILON)
		return 0;

	double lv = (l - l1) / (l2 - l1);
	double u = DBL_MAX;
	double v = DBL_MAX;

	for (int k = 0; k < 3; ++k)
		{
			if (h[k] > DBL_EPSILON)
				{
					u = fmin (fabs ((1 - l) / h[k]), u);
					v = fmin (fabs ((1 - lv) / h[k]), v);
				}
			else if (h[k] < -DBL_EPSILON)
				{
					u = fmin (fabs (l / h[k]), u);
					v = fmin (fabs (lv / h[k]), v);
				}
		}

	v = fabs (l2 - l1) * v;
	return fmin (u, v);
}

/* Collect the page-space bounding boxes of embedded images in DP.
   This is done lazily from the render thread because most EmuReader
   users do not enable image protection.  The result is cached in DP
   until the display list is dropped. */
static void
theme_ensure_page_images (fz_context *ctx, DocState *doc_state, DocPage *dp)
{
	if (!ctx || !doc_state || !dp)
		return;

	pthread_mutex_lock (&dp->mutex);
	if (dp->images_loaded)
		{
			pthread_mutex_unlock (&dp->mutex);
			return;
		}

	pthread_mutex_lock (&doc_state->doc_mutex);
	fz_page *page = NULL;
	fz_stext_page *stext = NULL;
	fz_rect *rects = NULL;
	int count = 0;
	bool ok = false;

	fz_var (page);
	fz_var (stext);
	fz_var (rects);
	fz_var (count);
	fz_var (ok);

	fz_try (ctx)
		{
			page = fz_load_page (ctx, doc_state->doc, dp->page_num);
			fz_stext_options options = { 0 };
			/* We only need image rectangles.  Ignoring ActualText
			   avoids a MuPDF assertion on malformed ActualText
			   spans (for example in some Adobe InDesign PDFs). */
			options.flags = (FZ_STEXT_PRESERVE_IMAGES
					 | FZ_STEXT_IGNORE_ACTUALTEXT);
			stext = fz_new_stext_page_from_page (ctx, page, &options);

			int total = 0;
			for (fz_stext_block *blk = stext->first_block;
			     blk != NULL; blk = blk->next)
				{
					if (blk->type == FZ_STEXT_BLOCK_IMAGE)
						total++;
				}

			if (total > 0)
				{
					rects = calloc ((size_t) total, sizeof (fz_rect));
					if (rects)
						{
							for (fz_stext_block *blk =
							     stext->first_block;
							     blk != NULL; blk = blk->next)
								{
									if (blk->type
									    != FZ_STEXT_BLOCK_IMAGE)
										continue;
									fz_rect r = blk->bbox;
									if (r.x1 <= r.x0
									    || r.y1 <= r.y0)
										continue;
									rects[count++] = r;
								}
						}
				}
			ok = true;
		}
	fz_always (ctx)
		{
			if (stext)
				fz_drop_stext_page (ctx, stext);
			if (page)
				fz_drop_page (ctx, page);
		}
	fz_catch (ctx)
		{
			ok = false;
		}
	pthread_mutex_unlock (&doc_state->doc_mutex);

	if (ok)
		{
			free (dp->image_rects);
			dp->image_rects = rects;
			dp->image_count = count;
		}
	else
		{
			free (rects);
		}

	dp->images_loaded = true;
	pthread_mutex_unlock (&dp->mutex);
}

/* Convert page-space image boxes to integer pixel boxes. */
static ThemePixelBox *
theme_image_boxes (DocPage *dp, fz_matrix ctm, int width, int height,
		   int *out_count)
{
	*out_count = 0;
	if (!dp || dp->image_count <= 0)
		return NULL;

	ThemePixelBox *boxes =
		calloc ((size_t) dp->image_count, sizeof (ThemePixelBox));
	if (!boxes)
		return NULL;

	int n = 0;
	for (int i = 0; i < dp->image_count; ++i)
		{
			fz_rect r = fz_transform_rect (dp->image_rects[i], ctm);
			int x0 = (int) floorf (r.x0);
			int y0 = (int) floorf (r.y0);
			int x1 = (int) ceilf (r.x1);
			int y1 = (int) ceilf (r.y1);

			if (x0 < 0)
				x0 = 0;
			if (y0 < 0)
				y0 = 0;
			if (x1 > width)
				x1 = width;
			if (y1 > height)
				y1 = height;
			if (x1 <= x0 || y1 <= y0)
				continue;

			boxes[n++] = (ThemePixelBox) { x0, y0, x1, y1 };
		}

	*out_count = n;
	return boxes;
}

static bool
theme_pixel_is_image (int x, int y, const ThemePixelBox *boxes, int count)
{
	for (int i = 0; i < count; ++i)
		{
			if (x >= boxes[i].x0 && x < boxes[i].x1
			    && y >= boxes[i].y0 && y < boxes[i].y1)
				return true;
		}
	return false;
}

/* Apply the window's theme to a rendered RGB pixmap.

   The mapping is deliberately modeled after the rules used by
   Zathura (light/dark target colors, optional hue preservation and
   lightness adjustment) and Sioyek (image preservation).  Source
   white maps to the target background and source black maps to the
   target foreground. */
void
emureader_apply_window_theme (fz_context *ctx, fz_pixmap *pixmap,
			      DocState *doc_state, EmacsWinState *win_state,
			      DocPage *dp, fz_matrix ctm)
{
	if (!ctx || !pixmap || !win_state || !win_state->theme_enabled)
		return;

	int width = fz_pixmap_width (ctx, pixmap);
	int height = fz_pixmap_height (ctx, pixmap);
	int components = fz_pixmap_components (ctx, pixmap);
	if (width <= 0 || height <= 0 || components < 3)
		return;

	/* EmuReader renders opaque RGB pages.  Gate on exactly three
	   components instead of silently treating alpha as color data. */
	if (components != 3)
		return;

	bool protect_images = false;
	if (win_state->theme_image_policy == EMUREADER_IMAGE_PRESERVE)
		protect_images = true;
	else if (win_state->theme_image_policy == EMUREADER_IMAGE_AUTO)
		{
			theme_ensure_page_images (ctx, doc_state, dp);
			protect_images = true;

			/* A page consisting of one large image is most likely
			   a scan.  Do not preserve it, otherwise dark themes
			   would leave scanned books completely unchanged. */
			if (dp && dp->image_count == 1 && dp->image_rects)
				{
					fz_rect page_rect = dp->bbox;
					fz_rect image_rect = dp->image_rects[0];
					float page_area =
						fabsf ((page_rect.x1 - page_rect.x0)
						       * (page_rect.y1 - page_rect.y0));
					float image_area =
						fabsf ((image_rect.x1 - image_rect.x0)
						       * (image_rect.y1 - image_rect.y0));
					if (page_area > 0.0f
					    && image_area >= 0.95f * page_area)
						protect_images = false;
				}
		}
	else if (win_state->theme_image_policy == EMUREADER_IMAGE_MAP)
		protect_images = false;

	if (win_state->theme_image_policy != EMUREADER_IMAGE_MAP)
		theme_ensure_page_images (ctx, doc_state, dp);

	ThemePixelBox *boxes = NULL;
	int box_count = 0;
	if (protect_images && dp && dp->image_count > 0)
		boxes = theme_image_boxes (dp, ctm, width, height, &box_count);
	if (!boxes)
		box_count = 0;

	unsigned char *samples = fz_pixmap_samples (ctx, pixmap);
	int stride = fz_pixmap_stride (ctx, pixmap);

	double light[3] = {
		theme_clamp (win_state->theme_bg[0]),
		theme_clamp (win_state->theme_bg[1]),
		theme_clamp (win_state->theme_bg[2])
	};
	double dark[3] = {
		theme_clamp (win_state->theme_fg[0]),
		theme_clamp (win_state->theme_fg[1]),
		theme_clamp (win_state->theme_fg[2])
	};
	double l_light = theme_weights[0] * light[0]
		+ theme_weights[1] * light[1]
		+ theme_weights[2] * light[2];
	double l_dark = theme_weights[0] * dark[0]
		+ theme_weights[1] * dark[1]
		+ theme_weights[2] * dark[2];
	bool keep_hue = win_state->theme_keep_hue;
	bool adjust_lightness = win_state->theme_adjust_lightness;

	/* The hue-preserving formula has an interval-length denominator.
	   Themes with equally luminous background and foreground colors
	   are unusable for reading anyway; fall back to the luminance
	   gradient rather than dividing by zero. */
	if (keep_hue && fabs (l_light - l_dark) < 1e-9)
		keep_hue = false;

	for (int y = 0; y < height; ++y)
		{
			unsigned char *row = samples + (size_t) y * stride;
			for (int x = 0; x < width; ++x)
				{
					unsigned char *pixel =
						row + (size_t) x * components;
					if (box_count > 0
					    && theme_pixel_is_image (x, y, boxes,
								     box_count))
						continue;

					double rgb[3] = {
						pixel[0] / 255.0,
						pixel[1] / 255.0,
						pixel[2] / 255.0
					};
					double l = theme_weights[0] * rgb[0]
						+ theme_weights[1] * rgb[1]
						+ theme_weights[2] * rgb[2];
					double out[3];

					if (keep_hue)
						{
							double h[3] = {
								rgb[0] - l,
								rgb[1] - l,
								rgb[2] - l
							};
							double u = theme_colorumax (h, l,
										    l_dark,
										    l_light);
							double s = fabs (u) > DBL_EPSILON
								? 1.0 / u : 0.0;

							if (adjust_lightness)
								{
									double adj =
										l * l * l * l;
									l = (l - adj) * (s * 0.5) + adj;
								}

							l = l * (l_light - l_dark)
								+ l_dark;
							double su = s * theme_colorumax
								(h, l, l_dark, l_light);
							double tr1 = 1.0 - fmax (fmax (rgb[0],
										       rgb[1]),
										 rgb[2]);
							double tr2 = fmin (fmin (rgb[0],
										 rgb[1]),
										 rgb[2]);

							for (int k = 0; k < 3; ++k)
								out[k] =
									tr1 * (dark[k] - l_dark)
									+ tr2 * (light[k] - l_light)
									+ l + su * h[k];
						}
					else
						{
							if (adjust_lightness)
								l = l * l;
							for (int k = 0; k < 3; ++k)
								out[k] =
									l * (light[k] - dark[k])
									+ dark[k];
						}

					for (int k = 0; k < 3; ++k)
						{
							double v = theme_clamp (out[k]);
							pixel[k] =
								(unsigned char) lround
								(v * 255.0);
						}
				}
		}

	free (boxes);
}

/**
 * Toggle dark theme rendering for the current document page.
 *
 * Inverts the `invert` flag in the DocState, re-renders the current
 * page in a background thread, waits for it to finish, and updates
 * the Emacs overlay with the new image.
 *
 * @param env    Emacs module environment.
 * @param nargs  Argument count (unused).
 * @param args   Argument values (unused).
 * @param data   Additional data (unused).
 * Return:       EMACS_T on success, EMACS_NIL if no DocState is available.
 */

emacs_value
emacs_doc_invert(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		 void *data)
{
	(void)nargs;
	(void)data;

	DocState *doc_state = get_doc_state_ptr(env);

	if (!doc_state)
		{
			emacs_message(env, "No valid DocState user pointer found.");
			return EMACS_NIL;
		}

	int invert = env->extract_integer(env, args[0]);

	doc_state->invert = invert ? 1 : 0;

	return EMACS_T;
}

/**
 * Set the per-window theme colors and image strategy.
 *
 * Arguments: background R, G, B; foreground R, G, B; FLAGS; IMAGE-POLICY.
 * RGB values are floats in [0, 1].  FLAGS uses the bit values documented
 * at the top of this file.  IMAGE-POLICY is 0 (map images), 1 (preserve
 * images), or 2 (automatic scan-page detection).  Applying a changed
 * configuration invalidates the window cache and redraws the current page.
 */
emacs_value
emacs_window_set_theme (emacs_env *env, ptrdiff_t nargs, emacs_value *args,
			void *data)
{
	(void) nargs;
	(void) data;

	DocState *doc_state = NULL;
	EmacsWinState *win_state = NULL;
	emacs_value overlay = EMACS_NIL;

	if (!get_emureader_current_state (env, &doc_state, &win_state, &overlay))
		return EMACS_NIL;
	if (doc_state->pagecount <= 0)
		return EMACS_NIL;

	float bg[3];
	float fg[3];
	for (int k = 0; k < 3; ++k)
		bg[k] = fz_clamp (env->extract_float (env, args[k]), 0.0f, 1.0f);
	for (int k = 0; k < 3; ++k)
		fg[k] = fz_clamp (env->extract_float (env, args[k + 3]), 0.0f, 1.0f);

	int flags = env->extract_integer (env, args[6]);
	int image_policy = env->extract_integer (env, args[7]);
	if (image_policy < EMUREADER_IMAGE_MAP
	    || image_policy > EMUREADER_IMAGE_AUTO)
		image_policy = EMUREADER_IMAGE_AUTO;

	bool enabled = (flags & EMUREADER_THEME_ENABLED) != 0;
	bool keep_hue = (flags & EMUREADER_THEME_KEEP_HUE) != 0;
	bool adjust_lightness = (flags & EMUREADER_THEME_ADJUST_LIGHTNESS) != 0;

	bool changed =
		win_state->theme_enabled != enabled
		|| win_state->theme_keep_hue != keep_hue
		|| win_state->theme_adjust_lightness != adjust_lightness
		|| win_state->theme_image_policy != image_policy
		|| memcmp (win_state->theme_bg, bg, sizeof (bg)) != 0
		|| memcmp (win_state->theme_fg, fg, sizeof (fg)) != 0;

	if (!changed)
		return EMACS_T;

	wait_for_win_jobs (win_state);

	win_state->theme_enabled = enabled;
	win_state->theme_keep_hue = keep_hue;
	win_state->theme_adjust_lightness = adjust_lightness;
	win_state->theme_image_policy = image_policy;
	memcpy (win_state->theme_bg, bg, sizeof (bg));
	memcpy (win_state->theme_fg, fg, sizeof (fg));

	nullify_window_cache (win_state);
	build_cache_window (doc_state, win_state,
			    win_state->current_page_number);

	CachedPage *cp = win_state->current_cached_page;
	if (!wait_for_cached_page (cp))
		{
			emacs_message (env, "Failed to render the page.");
			return EMACS_NIL;
		}

	if (!display_cached_page (env, cp, overlay))
		{
			emacs_message (env, "Failed to display the rendered page.");
			return EMACS_NIL;
		}

	set_current_render_status (env);
	return EMACS_T;
}
