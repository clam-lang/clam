#pragma once

static int counter = 5;
static int *const at = &counter;
static int next(void) { return ++counter; }
#define NEXT (counter + 1)
