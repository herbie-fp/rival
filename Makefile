PYTHON ?= python3
PKG_DIR := rival-racket
PKG_NAME := rival
FFI_MANIFEST := rival-ffi/Cargo.toml

PLATFORM = $(shell racket -e "(display (path->string (system-library-subpath false)))" | tr '\\\\' '/')
LIB_NAME = $(shell racket -e "(display (string-append (if (eq? (system-type) 'windows) \"rival_ffi\" \"librival_ffi\") (bytes->string/utf-8 (system-type 'so-suffix))))")

FFI_BUILD = rival-ffi/target/release/$(LIB_NAME)
PKG_NATIVE_DIR = $(PKG_DIR)/private/native/$(PLATFORM)
PKG_NATIVE_LIB = $(PKG_NATIVE_DIR)/$(LIB_NAME)

.PHONY: build package install install-python uninstall clean nightly

build:
	cargo build --release --manifest-path=$(FFI_MANIFEST)
	mkdir -p $(PKG_NATIVE_DIR)
	cp $(FFI_BUILD) $(PKG_NATIVE_LIB)

package: build
	raco pkg create --format zip $(PKG_DIR)
	mv -f $(PKG_DIR).zip $(PKG_NAME).zip
	@if [ -f "$(PKG_DIR).zip.CHECKSUM" ]; then mv -f $(PKG_DIR).zip.CHECKSUM $(PKG_NAME).zip.CHECKSUM; fi

install: build
	raco pkg remove --user --batch --force --no-docs $(PKG_NAME) && echo "Warning: uninstalling $(PKG_NAME) and reinstalling local version" || :
	raco pkg install --user --batch --auto -D --type dir --link --name $(PKG_NAME) $(PKG_DIR)

install-python:
	$(PYTHON) -m pip install ./rival-python

uninstall:
	raco pkg remove --user --batch --force --no-docs $(PKG_NAME) || :

clean:
	cargo clean
	cargo clean --manifest-path=$(FFI_MANIFEST)
	rm -rf $(PKG_DIR)/private/native
	rm -f $(PKG_NAME).zip $(PKG_NAME).zip.CHECKSUM
	rm -f $(PKG_DIR).zip $(PKG_DIR).zip.CHECKSUM

nightly:
	bash infra/nightly.sh
