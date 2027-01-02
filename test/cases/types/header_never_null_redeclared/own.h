#pragma once

int marked_first(int *a, int *b) __attribute__((nonnull(1)));
int marked_first(int *a, int *b);

int marked_later(int *a, int *b);
int marked_later(int *a, int *b) __attribute__((nonnull(1)));

int each_marks_one(int *a, int *b) __attribute__((nonnull(1)));
int each_marks_one(int *a, int *b) __attribute__((nonnull(2)));

int with_restrict(int *restrict a) __attribute__((nonnull));
int with_restrict(int *a);

int in_type(int *_Nonnull a, int *b);
int in_type(int *a, int *b);

int takes(int (*f)(int *_Nonnull a));
int takes(int (*f)(int *a));
