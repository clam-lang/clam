#include <stdio.h>

typedef struct {
    unsigned x;
    unsigned y;
} Pair;

unsigned g = 5u;

unsigned f(unsigned v) {
    return v * 3u + 1u;
}

void touch(unsigned* v) {
    *v += 7u;
}

unsigned t0(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    unsigned w1 = 3u;
    while (w1 > 0u) {
        w1--;
        for (unsigned k2 = 0u; k2 < 1u; k2 += 1u)
            break;
        xs[(a + b) % 4u] &= ((n) & 3u);
        c++;
    }
    n = 9u;
    s.y--;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t1(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    s.x = (xs[i % 4u] & 3u - s.x);
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t2(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    if ((c) - (g < xs[i % 4u] ? 2u : 2u) == q.y)
        for (unsigned k1 = 0u; k1 < 3u; k1 += 1u) {
            xs[(a + b) % 4u] = (a * 1u & s.y);
        }
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t3(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    c--;
    {
        unsigned c_in = c + 1u;
        n += c_in;
        *p = ((2u == b) && (2u != 1u) && q.y <= q.y ? s.x : (2u) - 2u + 5u);
        if (xs[i % 4u] | 1u > *p - 1u && (b ^ s.x >= f(0u)))
            xs[(a + b) % 4u] |= 3u;
        else {
            xs[i % 4u] = b * 2u | 9u | xs[i % 4u];
        }
    }
    for (unsigned k2 = 0u; k2 < 1u; k2++) {
        if (!(*p & n <= (2u)))
            switch (g % 5u) {
                default:
                    a--;
                    ;
                    break;
                case 3u:
                    p[0]++;
                    break;
                case 0u:
                    c *= 3u;
                    break;
            }
    }
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t4(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    *p = (!(!(a < a)) ? *p | s.y & b - xs[0] : s.x);
    xs[i % 4u] <<= 3u;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t5(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    if (1u * c < 0u + 100u * q.y) {
        (a) = 0u ^ (9u) & 3u & 100u;
        if ((0u > *p) && xs[i % 4u] > g && (b == xs[0])) {
            if ((xs[i % 4u] > b & g) && ((3u > n) && 2u > 100u) && (g < 3u) || g < s.y)
                s.x &= 2u;
            c = (3u & 1u & (s.y < 3u ? s.y : 5u));
        } else
            (*p) = n + xs[i % 4u] & f(n) + s.y ^ 3u;
        for (unsigned k1 = 0u; k1 < 4u; k1 += 1u)
            {
                unsigned d2 = 0u;
                do {
                    d2++;
                    *p = n;
                    xs[(a + b) % 4u] <<= 1u;
                    ;
                } while (d2 < 2u && (!((!(n < g)) || 9u <= 9u)));
            }
    }
    *p = b;
    unsigned w3 = 1u;
    while (w3 > 0u) {
        w3--;
        touch(&s.y);
        if (f(b) - 5u | n != (b))
            {
                unsigned c_in = c + 1u;
                b += c_in;
                p[0]--;
                break;
            }
        else {
            if ((5u + n) <= b)
                continue;
            else {
                --a;
                --s.y;
            }
            ++xs[(a + b) % 4u];
        }
        s.y = b + n * b * (3u);
    }
    (s).x = 100u & 3u ^ n ^ s.y;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t6(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    b ^= ((s.y) & 3u);
    return ((s.y)) - 2u;
    if (s.x > (q.y))
        ;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t7(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    xs[i % 4u] ^= 2u;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t8(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    for (unsigned k1 = 0u; k1 < 3u; k1++) {
        if ((xs[0] <= 0u || (0u <= s.y)) || n < b) {
            --xs[i % 4u];
            unsigned d2 = 0u;
            do {
                d2++;
                --xs[(a + b) % 4u];
                touch(&b);
                touch(&xs[2]);
            } while (d2 < 3u && (q.y | g | 9u | 2u == f(q.y + xs[i % 4u])));
        } else if (b >= xs[0] ^ g)
            (*p) &= 1u;
        if ((0u) != *p + 3u ^ 100u) {
            xs[1] |= ((xs[i % 4u]) & 3u);
        }
    }
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t9(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    (a)++;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t10(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    {
        unsigned b_in = b + 1u;
        b += b_in;
        for (unsigned k2 = 0u; k2 < 4u; k2 += 1u)
            {
                unsigned d3 = 0u;
                do {
                    d3++;
                    (*p) = 5u & g | c * (a <= q.y ? q.y : 2u) ^ 3u + *p;
                } while (d3 < 1u && (b == q.y));
            }
    }
    if (!((g == 5u || (xs[i % 4u] > *p)) && 2u < 3u))
        for (unsigned k4 = 0u; k4 < 2u; k4++)
            if (((c < 1u) || b > *p ? 9u : f(n)) != f(n | 1u))
                p[0] *= 2u;
            else {
                xs[1] = q.y;
            }
    else {
        --(*p);
    }
    for (unsigned k5 = 0u; k5 < 1u; k5++)
        {
            unsigned w6 = 3u;
            while (w6 > 0u) {
                w6--;
                c = 0u;
                if (!(!(s.y > s.y))) {
                    continue;
                } else
                    return xs[i % 4u];
                if ((*p) | c * 3u == 1u) {
                    *p = s.y;
                    xs[1] <<= 1u;
                    *p = a * 3u | a ^ xs[0] + b;
                }
            }
        }
    a = s.x - 0u * 0u;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t11(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    unsigned w1 = 2u;
    while (w1 > 0u) {
        w1--;
        (a) = (g ^ xs[i % 4u] - n);
        return g * xs[0];
    }
    return a - 9u;
    (s).x = (*p) ^ c | xs[0] * 1u * xs[0] - g;
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t12(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    if (!(n <= b || ((xs[i % 4u] >= *p) && g == 100u))) {
        for (unsigned k1 = 0u; k1 < 3u; k1 += 1u)
            if (((5u != s.y) && 9u > s.x && ((a >= q.y) && c <= 9u)) || (q.y == *p || (3u < n)) || s.x > n)
                (*p) |= 3u;
        if (!((s.y <= g ? 2u : 2u) <= s.y)) {
            unsigned w2 = 2u;
            while (w2 > 0u) {
                w2--;
                b &= 2u;
            }
            if (xs[i % 4u] * 0u * 9u < s.y * s.y | a)
                g -= 2u;
        }
        g = (g != s.y ? ((n > 2u) || g != 1u ? (2u > c ? s.y : xs[i % 4u]) : (q.y < 0u ? xs[0] : s.y)) : q.y | (5u));
    } else {
        xs[(a + b) % 4u]++;
        unsigned w3 = 2u;
        while (w3 > 0u) {
            w3--;
            (a)++;
        }
        return (xs[0] | xs[i % 4u]) | *p ^ 1u + 5u & *p;
    }
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

unsigned t13(unsigned a, unsigned b, unsigned c, unsigned xs_in[4], unsigned* p, Pair s, Pair* q0) {
    unsigned xs[4] = { xs_in[0], xs_in[1], xs_in[2], xs_in[3] };
    Pair q = *q0;
    unsigned n = a + 1u;
    unsigned i = b % 4u;
    if (1u != 2u || (b < g || (n > 9u)) || (1u * xs[0] > q.y & b))
        (s).x -= 3u;
    else
        if (n != xs[i % 4u] + g & f(0u)) {
            ;
        }
    (s).x = g;
    {
        unsigned b_in = b + 1u;
        a += b_in;
        {
            unsigned a_in = a + 1u;
            b += a_in;
            unsigned w3 = 2u;
            while (w3 > 0u) {
                w3--;
                ;
                c = q.y;
            }
            for (unsigned k4 = 0u; k4 < 4u; k4++) {
                *p = (((3u < q.y) && b >= g) || (b <= 9u) || xs[i % 4u] >= 1u ? f(xs[0]) : *p & b - 9u);
                xs[1] |= 2u;
            }
        }
        s.x = q.y;
    }
    return a ^ (b << 3u) ^ (c << 6u) ^ (n << 9u) ^ xs[0] ^ (xs[1] << 1u) ^ (xs[2] << 2u) ^ (xs[3] << 4u) ^ (s.x << 5u) ^ (s.y << 7u) ^ (*p << 8u) ^ g;
}

int main(void) {
    unsigned xs[4] = { 3u, 1000u, 7u, 4000000000u };
    unsigned cell[2] = { 11u, 13u };
    Pair s = { 17u, 19u };
    Pair t = { 23u, 29u };
    unsigned r = 0u;
    r = t0(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("0 %u %u\n", r, cell[0]);
    r = t0(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("0 %u %u\n", r, cell[0]);
    r = t0(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("0 %u %u\n", r, cell[0]);
    r = t0(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("0 %u %u\n", r, cell[0]);
    r = t1(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("1 %u %u\n", r, cell[0]);
    r = t1(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("1 %u %u\n", r, cell[0]);
    r = t1(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("1 %u %u\n", r, cell[0]);
    r = t1(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("1 %u %u\n", r, cell[0]);
    r = t2(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("2 %u %u\n", r, cell[0]);
    r = t2(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("2 %u %u\n", r, cell[0]);
    r = t2(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("2 %u %u\n", r, cell[0]);
    r = t2(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("2 %u %u\n", r, cell[0]);
    r = t3(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("3 %u %u\n", r, cell[0]);
    r = t3(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("3 %u %u\n", r, cell[0]);
    r = t3(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("3 %u %u\n", r, cell[0]);
    r = t3(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("3 %u %u\n", r, cell[0]);
    r = t4(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("4 %u %u\n", r, cell[0]);
    r = t4(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("4 %u %u\n", r, cell[0]);
    r = t4(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("4 %u %u\n", r, cell[0]);
    r = t4(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("4 %u %u\n", r, cell[0]);
    r = t5(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("5 %u %u\n", r, cell[0]);
    r = t5(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("5 %u %u\n", r, cell[0]);
    r = t5(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("5 %u %u\n", r, cell[0]);
    r = t5(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("5 %u %u\n", r, cell[0]);
    r = t6(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("6 %u %u\n", r, cell[0]);
    r = t6(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("6 %u %u\n", r, cell[0]);
    r = t6(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("6 %u %u\n", r, cell[0]);
    r = t6(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("6 %u %u\n", r, cell[0]);
    r = t7(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("7 %u %u\n", r, cell[0]);
    r = t7(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("7 %u %u\n", r, cell[0]);
    r = t7(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("7 %u %u\n", r, cell[0]);
    r = t7(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("7 %u %u\n", r, cell[0]);
    r = t8(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("8 %u %u\n", r, cell[0]);
    r = t8(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("8 %u %u\n", r, cell[0]);
    r = t8(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("8 %u %u\n", r, cell[0]);
    r = t8(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("8 %u %u\n", r, cell[0]);
    r = t9(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("9 %u %u\n", r, cell[0]);
    r = t9(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("9 %u %u\n", r, cell[0]);
    r = t9(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("9 %u %u\n", r, cell[0]);
    r = t9(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("9 %u %u\n", r, cell[0]);
    r = t10(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("10 %u %u\n", r, cell[0]);
    r = t10(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("10 %u %u\n", r, cell[0]);
    r = t10(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("10 %u %u\n", r, cell[0]);
    r = t10(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("10 %u %u\n", r, cell[0]);
    r = t11(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("11 %u %u\n", r, cell[0]);
    r = t11(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("11 %u %u\n", r, cell[0]);
    r = t11(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("11 %u %u\n", r, cell[0]);
    r = t11(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("11 %u %u\n", r, cell[0]);
    r = t12(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("12 %u %u\n", r, cell[0]);
    r = t12(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("12 %u %u\n", r, cell[0]);
    r = t12(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("12 %u %u\n", r, cell[0]);
    r = t12(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("12 %u %u\n", r, cell[0]);
    r = t13(1u, 2u, 3u, xs, &cell[0], s, &t);
    printf("13 %u %u\n", r, cell[0]);
    r = t13(4000000000u, 7u, 0u, xs, &cell[0], s, &t);
    printf("13 %u %u\n", r, cell[0]);
    r = t13(0u, 0u, 1u, xs, &cell[0], s, &t);
    printf("13 %u %u\n", r, cell[0]);
    r = t13(5u, 5u, 5u, xs, &cell[0], s, &t);
    printf("13 %u %u\n", r, cell[0]);
    return 0;
}
