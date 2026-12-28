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

#ifndef RENDER_CORE_H
#define RENDER_CORE_H

#include "emacs-module.h"
#include <mupdf/fitz.h>
#include <pthread.h>
#include <stdatomic.h>

#define MINRES 18
#define MAXRES 850
#define MAX_CACHE_SIZE 11
#define MAX_CACHE_WINDOW_SIZE (MAX_CACHE_SIZE / 2)

extern pthread_mutex_t g_mupdf_mutex[FZ_LOCK_MAX];
extern pthread_mutex_t g_job_mutex;
extern pthread_cond_t g_job_cond;

/* Represents what's the current status of the page */
/* in the entire rasterization and display process */

typedef enum
{
	PAGE_STATUS_EMPTY,
	PAGE_STATUS_RENDERING,
	PAGE_STATUS_READY,
	PAGE_STATUS_ERROR
} PageStatus;

/*************************************************************/
/* Representation of the document's page from MuPDF	     */
/* This contains only parsed page data without any	     */
/* knowledge of window, buffer or anything from the	     */
/* frontend. This is to be owned by a document's DocState    */
/* and be shared by all windows that are showing the same    */
/* document. Since it contains directly parsed data from     */
/* the document, it is expensive to be created and should be */
/* reused as much as possible				     */
/*************************************************************/

typedef struct
{
	int page_num;
	fz_display_list *display_list;
	fz_rect bbox;
	bool bounds_loaded;
	fz_rect *image_rects;
	int image_count;
	bool images_loaded;
	bool ready;
	atomic_int refcount;
	pthread_mutex_t mutex;
} DocPage;

/************************************************************************/
/* The primary representation of the entire document. DocState holds    */
/* DocPages and each EmacsWinState links to some DocState. It shall     */
/* have the important MuPDF objects such as fz_context and fz_document, */
/* and for this reason, to follow MuPDF's multi-threading rules,        */
/* it must always be used by one thread at any given time.	        */
/************************************************************************/

typedef struct
{
	fz_context *ctx;
	fz_locks_context locks;
	fz_document *doc;
	/* Serialises page-level MuPDF document access between layout,
	   rendering, and theme measurement threads.  Always acquire after a
	   DocPage mutex. */
	pthread_mutex_t doc_mutex;

	DocPage *doc_pages;

	char *path;
	int pagecount;
	fz_outline *outline;
	float frame_scale; // Emacs' frame-scale-factor
	int invert;

	atomic_int active_jobs;
	atomic_int bounds_loaded_count;
	bool is_reloading;
} DocState;

/**************************************************************/
/* This represents rasterized image of a page that has been   */
/* produced via load_page_dl and draw_page_thread. This image */
/* has specific properties such as invert, resolution, etc.   */
/* The image is to be owned by an EmacsWinState, i.e., an     */
/* Emacs Window.					      */
/**************************************************************/

typedef struct
{
	int page_num;
	int imgw, imgh;
	char *img_data;
	size_t img_size;
	PageStatus status;
	pthread_mutex_t mutex;
	pthread_cond_t cond;
} CachedPage;

/**********************************************************************/
/* Representation of the document's specific state in a given Emacs   */
/* Window. All window-specific operations, such as zooming, rotating, */
/* etc. must be done using this. For each window we keep a separate   */
/* cache_window and, of course, a distinct CachedPage to display.     */
/**********************************************************************/

typedef struct
{
	DocState *doc_state;

	float resolution;
	int rotate;

	int current_page_number;
	int current_window_index;

	CachedPage *cache_window[MAX_CACHE_SIZE];
	CachedPage *current_cached_page;

	/* Per-window theme rendering.  The target colors are stored as
	   normalized RGB values.  They are only used when theme_enabled is
	   non-nil.  Theme colors supersede the legacy document invert flag. */
	bool theme_enabled;
	float theme_bg[3];
	float theme_fg[3];
	bool theme_keep_hue;
	bool theme_adjust_lightness;
	int theme_image_policy;

	/* Continuous vertical scrolling support.  The layout arrays describe
	   page image geometry in Emacs pixels at the window's current
	   resolution and rotation.  The strip describes the currently
	   displayed window of pages around current_page_number. */
	bool continuous;
	bool continuous_layout_valid;
	float continuous_layout_resolution;
	int continuous_layout_rotate;
	float continuous_layout_frame_scale;
	int *continuous_page_tops;
	int *continuous_page_heights;
	int *continuous_page_widths;
	int continuous_strip_first;
	int continuous_strip_count;
	int continuous_strip_pages[3];
	int continuous_strip_offsets[4];
	int continuous_strip_heights[3];
	int continuous_strip_widths[3];
	int continuous_strip_width;
	int continuous_strip_height;
	int continuous_window_height;

	atomic_int active_jobs;
	bool closing;
} EmacsWinState;

int
load_page_dl(DocState *state, DocPage *dp);
void *
draw_page_thread(void *arg);
void
build_cache_window(DocState *doc_state, EmacsWinState *win_state, int n);

/* Continuous vertical scrolling operations. */
void
free_continuous_layout(EmacsWinState *win_state);
int
continuous_ensure_layout(DocState *doc_state, EmacsWinState *win_state);
bool
display_continuous_window(emacs_env *env, EmacsWinState *win_state,
			  emacs_value overlay);
void
continuous_center_current_page(emacs_env *env, EmacsWinState *win_state);
void
continuous_capture_anchor(emacs_env *env, EmacsWinState *win_state,
			  int *page_out, float *anchor_out);
void
continuous_restore_anchor(emacs_env *env, EmacsWinState *win_state,
			  int page, float anchor);
void
slide_cache_window_forward(DocState *state, EmacsWinState *win_state);
void
slide_cache_window_backward(DocState *state, EmacsWinState *win_state);

// Emacs module functions
emacs_value
emacs_load_doc(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);
emacs_value
emacs_doc_window_create(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
			void *data);
emacs_value
emacs_doc_window_close(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		       void *data);
emacs_value
emacs_set_window_continuous(emacs_env *env, ptrdiff_t nargs,
			    emacs_value *args, void *data);
emacs_value
emacs_continuous_sync(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		      void *data);
emacs_value
emacs_continuous_refresh(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
			 void *data);
emacs_value
emacs_continuous_page_info(emacs_env *env, ptrdiff_t nargs,
			   emacs_value *args, void *data);
emacs_value
emacs_next_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);
emacs_value
emacs_prev_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);
emacs_value
emacs_first_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		 void *data);
emacs_value
emacs_last_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);
emacs_value
emacs_goto_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);
emacs_value
emacs_doc_scale_page(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		     void *data);
emacs_value
emacs_doc_rotate(emacs_env *env, ptrdiff_t nargs, emacs_value *args,
		 void *data);
emacs_value
emacs_redisplay_doc(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);

emacs_value
emacs_close_doc(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data);

#endif // RENDER_CORE_H
