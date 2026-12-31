#pragma once
struct big { char name[1024]; int n; };
/* As a record that is read once and not changed after that. */
struct fixed { const char name[1024]; int grid[16][16]; int n; };
