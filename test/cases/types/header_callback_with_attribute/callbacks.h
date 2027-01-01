#pragma once
#include <stdlib.h>

typedef void (*leaves)(int) __attribute__((noreturn));

void on_error(void (*leave)(int) __attribute__((noreturn)));
void on_error_by_name(leaves leave);
void on_errors(void (*each[2])(int) __attribute__((noreturn)));
struct handlers { leaves leave; int count; };
extern leaves last;

static inline void fine(void (*stop)(int)) { stop(3); }
