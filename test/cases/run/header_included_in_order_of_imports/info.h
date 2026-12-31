#pragma once
/* Fine before <sys/stat.h>, which has `#define st_mtime st_mtim.tv_sec`. */
struct info { long st_mtime; int links; };
