#pragma once
struct s { int module; int type; int using; int defer; int auto_; int nullptr_; int in; int len; int fn; int clam_0; int main; };
static inline int sum(struct s v) { return v.module + v.type * 2 + v.using * 3 + v.defer * 4 + v.in * 5 + v.len * 6 + v.fn * 7 + v.clam_0 * 8 + v.main * 9; }
