#include <stdio.h>
#include <string.h>

#define MAX 16

typedef struct {
    int items[MAX];
    int top;
} Stack;

typedef struct {
    const char *word;
    int count;
} Entry;

static int length(const char s[]) {
    int n = 0;
    while (s[n] != '\0')
        n++;
    return n;
}

static void reverse(char s[]) {
    int i, j;
    char c;
    for (i = 0, j = length(s) - 1; i < j; i++, j--) {
        c = s[i];
        s[i] = s[j];
        s[j] = c;
    }
}

static int to_int(const char s[]) {
    int i = 0, n = 0, sign = 1;
    while (s[i] == ' ')
        i++;
    if (s[i] == '-' || s[i] == '+')
        sign = (s[i++] == '-') ? -1 : 1;
    for (; s[i] >= '0' && s[i] <= '9'; i++)
        n = 10 * n + (s[i] - '0');
    return sign * n;
}

static void to_text(int n, char s[]) {
    int i = 0, sign = n;
    if (sign < 0)
        n = -n;
    do {
        s[i++] = n % 10 + '0';
    } while ((n /= 10) > 0);
    if (sign < 0)
        s[i++] = '-';
    s[i] = '\0';
    reverse(s);
}

static int search(int x, const int v[], int n) {
    int low = 0, high = n - 1, mid;
    while (low <= high) {
        mid = (low + high) / 2;
        if (x < v[mid])
            high = mid - 1;
        else if (x > v[mid])
            low = mid + 1;
        else
            return mid;
    }
    return -1;
}

static void sort(int v[], int n) {
    int gap, i, j, temp;
    for (gap = n / 2; gap > 0; gap /= 2)
        for (i = gap; i < n; i++)
            for (j = i - gap; j >= 0 && v[j] > v[j + gap]; j -= gap) {
                temp = v[j];
                v[j] = v[j + gap];
                v[j + gap] = temp;
            }
}

static int bits(unsigned x) {
    int b;
    for (b = 0; x != 0; x >>= 1)
        if (x & 01)
            b++;
    return b;
}

static int gcd(int a, int b) {
    while (b != 0) {
        int t = a % b;
        a = b;
        b = t;
    }
    return a;
}

static void push(Stack *s, int x) {
    if (s->top < MAX)
        s->items[s->top++] = x;
}

static int pop(Stack *s) {
    return s->top > 0 ? s->items[--s->top] : -1;
}

// two pops, one after the other: C does not say which operand of `+` is read first
static int popped(Stack *s) {
    int first = pop(s);
    int second = pop(s);
    return first * 10 + second;
}

static int words(const char s[]) {
    int i, n = 0, inside = 0;
    for (i = 0; s[i] != '\0'; i++) {
        if (s[i] == ' ' || s[i] == '\n' || s[i] == '\t')
            inside = 0;
        else if (!inside) {
            inside = 1;
            ++n;
        }
    }
    return n;
}

static int compare(const char a[], const char b[]) {
    int i;
    for (i = 0; a[i] == b[i]; i++)
        if (a[i] == '\0')
            return 0;
    return a[i] - b[i];
}

static int sieve(int limit) {
    char composite[100] = { 0 };
    int count = 0;
    for (int i = 2; i < limit; i++) {
        if (composite[i])
            continue;
        count++;
        for (int j = i * i; j < limit; j += i)
            composite[j] = 1;
    }
    return count;
}

static void multiply(int a[2][2], int b[2][2], int out[2][2]) {
    for (int i = 0; i < 2; i++)
        for (int j = 0; j < 2; j++) {
            out[i][j] = 0;
            for (int k = 0; k < 2; k++)
                out[i][j] += a[i][k] * b[k][j];
        }
}

int main(void) {
    char text[MAX] = "hello";
    char number[MAX];
    int v[8] = { 9, 3, 7, 1, 8, 2, 6, 4 };
    int a[2][2] = { { 1, 2 }, { 3, 4 } };
    int b[2][2] = { { 5, 6 }, { 7, 8 } };
    int c[2][2];
    Stack stack = { { 0 }, 0 };
    Entry entries[2] = { { "one", 1 }, { "two", 2 } };

    reverse(text);
    to_text(-1234, number);
    sort(v, 8);
    multiply(a, b, c);
    push(&stack, 3);
    push(&stack, 5);
    printf("%s %d %s %d\n", text, to_int("  -42"), number, search(7, v, 8));
    printf("%d %d %d %d\n", bits(0xf0f0u), gcd(84, 36), popped(&stack), words("the quick\tbrown\nfox "));
    printf("%d %d %d %d %d\n", compare("abc", "abd"), compare("same", "same"), sieve(100), c[0][0] + c[1][1], entries[1].count + length(entries[0].word));
    return 0;
}
