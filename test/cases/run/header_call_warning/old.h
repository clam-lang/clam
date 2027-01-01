#pragma once

__attribute__((warning("say \"no\" { \\ twice"))) static inline int careful(int n) { return n + 1; }
[[gnu::warning("new form")]] static inline int modern(int n) { return n + 2; }
// A text can look like the end of its attribute, or have another one in it.
__attribute__((warning("ends \"))) early"))) static inline int early(int n) { return n; }
__attribute__((deprecated("was __attribute__((error(\"x\"))) before"))) static inline int replaced(int n) { return n; }
