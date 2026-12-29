#pragma once

#include <cstddef>

// A growable character buffer. It lives on the C stack and falls back to
// memory from R_alloc(), so an R error can never leak it.
struct tidy_buffer {
  char stack[1024];
  char* data;
  size_t size;
  tidy_buffer() : data(stack), size(sizeof(stack)) {}
  char* reserve(size_t n);
};

// Tidies the `n` bytes of `in` into `out`, which needs room for `n + 2` bytes.
// Returns the length of the result, which is NUL terminated.
size_t tidy_path(const char* in, size_t n, char* out);
