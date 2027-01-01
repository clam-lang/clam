#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

enum kind { NUMBER, PLUS, MINUS, STAR, SLASH, OPEN, CLOSE, END };

struct token {
    enum kind kind;
    long value;
};

struct node {
    int value;
    struct node *next;
};

#define FLAG_A 0x01
#define FLAG_B 0x02
#define FLAG_C 0x04
#define POOL 8

static const char *input;
static struct token current;
static struct node pool[POOL];
static int used = 0;

static void advance(void) {
    while (isspace((unsigned char)*input))
        input++;
    if (*input == '\0') {
        current.kind = END;
        return;
    }
    if (isdigit((unsigned char)*input)) {
        char *end;
        current.kind = NUMBER;
        current.value = strtol(input, &end, 10);
        input = end;
        return;
    }
    switch (*input++) {
    case '+': current.kind = PLUS; break;
    case '-': current.kind = MINUS; break;
    case '*': current.kind = STAR; break;
    case '/': current.kind = SLASH; break;
    case '(': current.kind = OPEN; break;
    case ')': current.kind = CLOSE; break;
    default: current.kind = END; break;
    }
}

static long expression(void);

static long primary(void) {
    long value = 0;
    if (current.kind == NUMBER) {
        value = current.value;
        advance();
    } else if (current.kind == OPEN) {
        advance();
        value = expression();
        if (current.kind == CLOSE)
            advance();
    } else if (current.kind == MINUS) {
        advance();
        value = -primary();
    }
    return value;
}

static long term(void) {
    long value = primary();
    while (current.kind == STAR || current.kind == SLASH) {
        enum kind op = current.kind;
        advance();
        long right = primary();
        if (op == STAR)
            value *= right;
        else if (right != 0)
            value /= right;
    }
    return value;
}

static long expression(void) {
    long value = term();
    for (;;) {
        if (current.kind == PLUS) {
            advance();
            value += term();
        } else if (current.kind == MINUS) {
            advance();
            value -= term();
        } else
            break;
    }
    return value;
}

static long evaluate(const char *text) {
    input = text;
    advance();
    return expression();
}

static struct node *prepend(struct node *list, int value) {
    struct node *n = &pool[used++];
    n->value = value;
    n->next = list;
    return n;
}

static int total(const struct node *list) {
    int sum = 0;
    for (const struct node *n = list; n != NULL; n = n->next)
        sum += n->value;
    return sum;
}

static struct node *reversed(struct node *list) {
    struct node *previous = NULL;
    while (list) {
        struct node *next = list->next;
        list->next = previous;
        previous = list;
        list = next;
    }
    return previous;
}

static int add(int a, int b) { return a + b; }
static int subtract(int a, int b) { return a - b; }
static int multiply(int a, int b) { return a * b; }

static int (*const operations[])(int, int) = { add, subtract, multiply };

static int apply_all(int a, int b) {
    int result = 0;
    for (size_t i = 0; i < sizeof operations / sizeof operations[0]; i++)
        result = result * 10 + operations[i](a, b);
    return result;
}

static unsigned toggle(unsigned flags) {
    flags |= FLAG_A | FLAG_C;
    flags &= ~FLAG_B;
    if (flags & FLAG_C)
        flags ^= FLAG_A;
    return flags;
}

int main(void) {
    struct node *list = NULL;
    char line[64];
    for (int i = 1; i <= 4; i++)
        list = prepend(list, i * i);
    list = reversed(list);
    snprintf(line, sizeof line, "%ld %ld %ld", evaluate("1 + 2 * 3"), evaluate("(1 + 2) * -3"), evaluate("100 / 7 - 4"));
    printf("%s | %d %d | %d | %u | %zu\n", line, total(list), list->value, apply_all(7, 3), toggle(FLAG_B), strlen(line));
    return 0;
}
