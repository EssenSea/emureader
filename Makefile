### Makefile for EMuReader’s dynamic module

## Copyright (C) 2025-2026 Free Software Foundation, Inc.

# Author: Divya Ranjan Pattanaik <divya@dialetheia.xyz>
#         Tushar <tusharhero@sdf.org>

## This program is free software; you can redistribute it and/or modify
## it under the terms of the GNU General Public License as published by
## the Free Software Foundation, either version 3 of the License, or
## (at your option) any later version.
##
## This program is distributed in the hope that it will be useful,
## but WITHOUT ANY WARRANTY; without even the implied warranty of
## MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
## GNU General Public License for more details.
##
## You should have received a copy of the GNU General Public License
## along with this program.  If not, see <https://www.gnu.org/licenses/>.

# Detect platforms
OS_NAME := $(shell uname)
HAVE_GUIX := $(shell command -v guix >/dev/null 2>&1 && echo yes || echo no)
HAVE_NIX  := $(shell command -v nix >/dev/null 2>&1 && echo yes || echo no)
HAVE_DNF  := $(shell command -v dnf >/dev/null 2>&1 && echo yes || echo no)
USE_PKGCONFIG := yes
SORT := $(shell command -v gsort >/dev/null 2>&1 && echo gsort || echo sort)

ifeq ($(HAVE_GUIX),yes)
  $(info Guix detected: skipping pkg-config checks.)
  USE_PKGCONFIG := no
else ifeq ($(HAVE_NIX),yes)
  $(info Nix detected: skipping pkg-config checks.)
  USE_PKGCONFIG := no
else ifeq ($(HAVE_DNF),yes)
  $(info dnf detected: skipping pkg-config checks.)
  USE_PKGCONFIG := no
else ifeq ($(OS_NAME),Darwin)
  $(info macOS detected: skipping pkg-config and using Homebrew for MuPDF paths.)
  USE_PKGCONFIG := no
else ifeq ($(OS_NAME),FreeBSD)
  $(info FreeBSD detected: skipping pkg-config checks.)
  USE_PKGCONFIG := no
else ifeq ($(OS_NAME),OpenBSD)
  $(info OpenBSD detected: skipping pkg-config checks.)
  USE_PKGCONFIG := no
endif

ifeq ($(OS_NAME),Darwin)
  SO := dylib
else ifneq ($(filter MINGW%, $(OS_NAME)),)
  SO := dll
else
  SO := so
endif

# Compiler and base flags
CFLAGS += -Wall -Wextra -fPIC
LDFLAGS :=
EMACS = emacs --batch -Q --eval '(setq enable-dir-local-variables nil)' -L .

ifeq ($(OS_NAME),Darwin)
  CFLAGS += -DMACOS
  LDFLAGS += -dynamiclib
else
  CFLAGS += -DLINUX -pthread
  LDFLAGS += -shared -lpthread
endif

# Required MuPDF version
REQUIRED_VERSION := 1.26.0

# --- MuPDF detection and flags ---
ifeq ($(USE_PKGCONFIG),yes)
  PKG_EXISTS := $(shell pkg-config --exists mupdf && echo yes || echo no)
  ifeq ($(PKG_EXISTS),no)
    $(error "MuPDF not found via pkg-config. Please install it or set PKG_CONFIG_PATH.")
  endif

  MUPDF_VERSION := $(shell pkg-config --modversion mupdf)
  VER_OK := $(shell [ "$$(printf '%s\n' $(REQUIRED_VERSION) $(MUPDF_VERSION) | $(SORT) -V | head -n1)" = "$(REQUIRED_VERSION)" ] && echo yes || echo no)
  ifeq ($(VER_OK),no)
    $(error "MuPDF version $(MUPDF_VERSION) too old. Require ≥ $(REQUIRED_VERSION).")
  endif

  CFLAGS += $(shell pkg-config --cflags mupdf)
  LDFLAGS += $(shell pkg-config --libs mupdf)
else ifeq ($(OS_NAME),Darwin)
  # macOS manual detection via brew
  BREW_PREFIX := $(shell brew --prefix mupdf 2>/dev/null)
  ifeq ($(BREW_PREFIX),)
    $(error "MuPDF not found via Homebrew. Run: brew install mupdf")
  endif
  MUPDF_VERSION := $(shell grep -o '[0-9][^"]*' $(BREW_PREFIX)/include/mupdf/fitz/version.h | head -n1)
  VER_OK := $(shell [ "$$(printf '%s\n' $(REQUIRED_VERSION) $(MUPDF_VERSION) | $(SORT) -V | head -n1)" = "$(REQUIRED_VERSION)" ] && echo yes || echo no)
  ifeq ($(VER_OK),no)
    $(error "MuPDF version $(MUPDF_VERSION) too old. Require ≥ $(REQUIRED_VERSION).")
  endif
  CFLAGS += -I$(BREW_PREFIX)/include
  LDFLAGS += -L$(BREW_PREFIX)/lib -lmupdf
else ifeq ($(OS_NAME),OpenBSD)
  CFLAGS += -I/usr/local/include
  LDFLAGS += -L/usr/local/lib -lmupdf
else
  # Generic fallback for Guix/Nix
  CFLAGS += -DMUPDF_NO_PKGCONFIG
  LDFLAGS += -lmupdf
endif

# --- Build Rules ---
LIB_NAME := emureader-dyn.$(SO)
SRCS := $(wildcard render/*.c)
OBJS := $(SRCS:%.c=%.o)
HEADERS := $(wildcard render/*.h)

EL_SRCS := $(filter-out .* emureader-autoloads.el,$(wildcard *.el))
ELC := $(EL_SRCS:%.el=%.elc)
CHECKDOCC_SRCS := $(filter-out emureader-pkg.el,$(EL_SRCS))

.PHONY: all clean checkdoc autoloads module test test-theme test-history
.PHONY: gui-test gui-test-theme gui-test-history gui-test-continuous

all: emureader-autoloads.el checkdoc $(ELC) $(LIB_NAME)

.PHONY: check
check: all test

autoloads: emureader-autoloads.el

module: $(LIB_NAME)

$(LIB_NAME): $(OBJS)
	$(CC) -o $@.tmp $^ $(LDFLAGS)
	mv -f $@.tmp $@

$(OBJS): $(HEADERS)

%.o: %.c
	$(CC) $(CFLAGS) -c $< -o $@

%.elc: %.el $(LIB_NAME)
	 $(EMACS) -f batch-byte-compile $<

emureader-autoloads.el: $(EL_SRCS)
	rm -f emureader-autoloads.el
	$(EMACS) -f loaddefs-generate-batch $@ .

checkdoc: $(EL_SRCS)
	$(EMACS) $(foreach file, $(CHECKDOCC_SRCS), --eval '(checkdoc-file "$(file)")')

test: $(LIB_NAME)
	$(EMACS) -l test/emureader-theme-tests.el -f ert-run-tests-batch-and-exit
	$(EMACS) -l test/emureader-history-tests.el -f ert-run-tests-batch-and-exit
	$(EMACS) -l test/emureader-keymap-tests.el -f ert-run-tests-batch-and-exit
	$(EMACS) -l test/emureader-core-tests.el -f ert-run-tests-batch-and-exit

gui-test: $(LIB_NAME)
	emacs -Q -L . -l test/emureader-theme-gui-tests.el
	emacs -Q -L . -l test/emureader-history-gui-tests.el
	emacs -Q -L . -l test/emureader-continuous-gui-tests.el
	emacs -Q -L . -l test/emureader-continuous-history-gui-tests.el
	emacs -Q -L . -l test/emureader-continuous-window-gui-tests.el
	emacs -Q -L . -l test/emureader-multidoc-gui-tests.el

test-theme: $(LIB_NAME)
	$(EMACS) -l test/emureader-theme-tests.el -f ert-run-tests-batch-and-exit

test-history: $(LIB_NAME)
	$(EMACS) -l test/emureader-history-tests.el -f ert-run-tests-batch-and-exit

gui-test-theme: $(LIB_NAME)
	emacs -Q -L . -l test/emureader-theme-gui-tests.el

gui-test-history: $(LIB_NAME)
	emacs -Q -L . -l test/emureader-history-gui-tests.el

gui-test-continuous: $(LIB_NAME)
	emacs -Q -L . -l test/emureader-continuous-gui-tests.el
	emacs -Q -L . -l test/emureader-continuous-history-gui-tests.el
	emacs -Q -L . -l test/emureader-continuous-window-gui-tests.el

clean:
	rm -f emureader-autoloads.el
	rm -f $(ELC)
	rm -f $(OBJS) $(LIB_NAME) $(LIB_NAME).tmp
