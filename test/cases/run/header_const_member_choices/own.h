struct fixed { const int id; int uses; };
static inline struct fixed fixed_of(int id) { return (struct fixed){ id, id }; }
static inline int sum(struct fixed a, struct fixed b) {
    return a.id * 1000 + a.uses * 100 + b.id * 10 + b.uses;
}
