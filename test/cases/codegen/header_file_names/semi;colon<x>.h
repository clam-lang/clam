#pragma once
typedef struct { int w; } Size4;
struct shape4 { struct { float side; struct { int deep; } inner; } corner; union { int a; float b; } either; };
typedef union { int i; float f; } Either4;
