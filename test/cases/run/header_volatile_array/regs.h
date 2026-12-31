#pragma once
/* As the registers of a device are declared. */
struct device { volatile int regs[2]; int n; };
static inline int device_sum(const struct device *d) { return d->regs[0] + d->regs[1] + d->n; }

struct cell { volatile int value; };
struct grid { struct cell cells[2][2]; };
static inline int grid_sum(const struct grid *g) {
  return g->cells[0][0].value + g->cells[0][1].value * 10 + g->cells[1][0].value * 100 + g->cells[1][1].value * 1000;
}
