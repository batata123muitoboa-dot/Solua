#define _GNU_SOURCE
#include <gtk/gtk.h>
#include <math.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define MAX_DEPTH 1500
#define LINE_AT(arr, i) ((Line *)g_ptr_array_index((arr), (i)))

typedef enum { V_NULL, V_NUM, V_STR, V_BOOL, V_LIST, V_DICT } ValueType;
typedef enum { FLOW_OK, FLOW_BREAK, FLOW_RETURN, FLOW_ERROR } Flow;
typedef enum { C_RECT, C_CIRCLE, C_LINE, C_TEXT } CmdKind;

typedef struct Value Value;
typedef struct Scope Scope;
typedef struct Interpreter Interpreter;

struct Value {
    ValueType type;
    union {
        double num;
        gboolean boolean;
        char *str;
        GPtrArray *list;
        GHashTable *dict;
    };
};

typedef struct { char *text; int num; const char *file; } Line;
typedef struct { GPtrArray *params; GPtrArray *lines; int from; int to; } Function;
typedef struct { Flow flow; Value *value; } ExecResult;
typedef struct { Interpreter *I; char *name; } Callback;
typedef struct { int kind; double x, y, w, h, size; GdkRGBA color; char *text; } Cmd;
typedef struct { GArray *cmds; GdkRGBA bg; } Canvas;
typedef void (*StmtFn)(Interpreter *, GPtrArray *);
typedef Value *(*BuiltinFn)(Interpreter *, GPtrArray *);

struct Scope {
    GHashTable *vars;
    Scope *parent;
};

struct Interpreter {
    GHashTable *globals;
    GHashTable *functions;
    GHashTable *ui;
    GHashTable *imported;
    GPtrArray *sources;
    Scope *scope;
    Line *line;
    GtkWidget *window;
    GtkWidget *box;
    gboolean gtk_started;
    gboolean error;
    int depth;
};

typedef struct {
    const char *s;
    size_t p;
    Interpreter *I;
} Parser;

static Value *eval(Interpreter *I, const char *s);
static Value *expr_or(Parser *p);
static Value *call_named(Interpreter *I, const char *name, GPtrArray *args);
static Value *call_user(Interpreter *I, const char *name, GPtrArray *args);
static ExecResult execute_range(Interpreter *I, GPtrArray *lines, int from, int to);
static void val_free(Value *v);

static void solua_error(Interpreter *I, const char *fmt, ...) {
    if (I->error) return;
    va_list ap;
    va_start(ap, fmt);
    char *msg = g_strdup_vprintf(fmt, ap);
    va_end(ap);
    if (I->line) fprintf(stderr, "ERRO [%s:%d]: %s\n", I->line->file, I->line->num, msg);
    else fprintf(stderr, "ERRO: %s\n", msg);
    g_free(msg);
    I->error = TRUE;
}

static ExecResult flow_ok(void) { return (ExecResult){FLOW_OK, NULL}; }
static ExecResult flow_err(void) { return (ExecResult){FLOW_ERROR, NULL}; }

static gboolean word_char(char c) {
    return g_ascii_isalnum(c) || c == '_' || (unsigned char)c >= 0x80;
}

static gboolean keyword(const char *s, const char *k) {
    return g_str_has_prefix(s, k) && !word_char(s[strlen(k)]);
}

static Value *val_new(ValueType t) {
    Value *v = g_new0(Value, 1);
    v->type = t;
    return v;
}
static Value *val_null(void) { return val_new(V_NULL); }
static Value *val_num(double n) { Value *v = val_new(V_NUM); v->num = n; return v; }
static Value *val_bool(gboolean b) { Value *v = val_new(V_BOOL); v->boolean = b; return v; }
static Value *val_str(const char *s) { Value *v = val_new(V_STR); v->str = g_strdup(s ? s : ""); return v; }
static Value *val_list(void) {
    Value *v = val_new(V_LIST);
    v->list = g_ptr_array_new_with_free_func((GDestroyNotify)val_free);
    return v;
}
static Value *val_dict(void) {
    Value *v = val_new(V_DICT);
    v->dict = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, (GDestroyNotify)val_free);
    return v;
}

static void val_free(Value *v) {
    if (!v) return;
    if (v->type == V_STR) g_free(v->str);
    else if (v->type == V_LIST) g_ptr_array_free(v->list, TRUE);
    else if (v->type == V_DICT) g_hash_table_destroy(v->dict);
    g_free(v);
}

static Value *val_copy(const Value *v) {
    if (!v) return val_null();
    switch (v->type) {
    case V_NUM: return val_num(v->num);
    case V_BOOL: return val_bool(v->boolean);
    case V_STR: return val_str(v->str);
    case V_LIST: {
        Value *n = val_list();
        for (guint i = 0; i < v->list->len; i++)
            g_ptr_array_add(n->list, val_copy(g_ptr_array_index(v->list, i)));
        return n;
    }
    case V_DICT: {
        Value *n = val_dict();
        GHashTableIter it;
        gpointer k, x;
        g_hash_table_iter_init(&it, v->dict);
        while (g_hash_table_iter_next(&it, &k, &x))
            g_hash_table_insert(n->dict, g_strdup(k), val_copy(x));
        return n;
    }
    default: return val_null();
    }
}

static gint cmp_keys(gconstpointer a, gconstpointer b) {
    return strcmp(*(char *const *)a, *(char *const *)b);
}

static GPtrArray *sorted_keys(const Value *v) {
    GPtrArray *keys = g_ptr_array_new();
    GHashTableIter it;
    gpointer k, x;
    g_hash_table_iter_init(&it, v->dict);
    while (g_hash_table_iter_next(&it, &k, &x)) g_ptr_array_add(keys, k);
    g_ptr_array_sort(keys, cmp_keys);
    return keys;
}

static char *value_string(const Value *v) {
    if (!v) return g_strdup("");
    switch (v->type) {
    case V_NULL: return g_strdup("nulo");
    case V_BOOL: return g_strdup(v->boolean ? "Verdadeiro" : "Falso");
    case V_NUM: {
        char buf[64];
        g_snprintf(buf, sizeof buf, "%.15g", v->num);
        return g_strdup(buf);
    }
    case V_STR: return g_strdup(v->str);
    case V_LIST: {
        GString *s = g_string_new("[");
        for (guint i = 0; i < v->list->len; i++) {
            if (i) g_string_append(s, ", ");
            char *x = value_string(g_ptr_array_index(v->list, i));
            g_string_append(s, x);
            g_free(x);
        }
        g_string_append_c(s, ']');
        return g_string_free(s, FALSE);
    }
    case V_DICT: {
        GString *s = g_string_new("{");
        GPtrArray *keys = sorted_keys(v);
        for (guint i = 0; i < keys->len; i++) {
            const char *k = g_ptr_array_index(keys, i);
            char *x = value_string(g_hash_table_lookup(v->dict, k));
            if (i) g_string_append(s, ", ");
            g_string_append_printf(s, "%s: %s", k, x);
            g_free(x);
        }
        g_ptr_array_free(keys, TRUE);
        g_string_append_c(s, '}');
        return g_string_free(s, FALSE);
    }
    }
    return g_strdup("");
}

static gboolean truthy(const Value *v) {
    if (!v) return FALSE;
    switch (v->type) {
    case V_BOOL: return v->boolean;
    case V_NUM: return v->num != 0;
    case V_STR: return *v->str != 0;
    case V_LIST: return v->list->len > 0;
    case V_DICT: return g_hash_table_size(v->dict) > 0;
    default: return FALSE;
    }
}

static gboolean numeric_text(const char *s, double *out) {
    while (g_ascii_isspace(*s)) s++;
    const char *c = s;
    if (*c == '-' || *c == '+') c++;
    if (!g_ascii_isdigit(*c) && !(*c == '.' && g_ascii_isdigit(c[1]))) return FALSE;
    if (strpbrk(s, "xXnNiI")) return FALSE;
    char *end = NULL;
    double d = g_ascii_strtod(s, &end);
    while (g_ascii_isspace(*end)) end++;
    if (*end) return FALSE;
    *out = d;
    return TRUE;
}

static double number(const Value *v) {
    if (!v) return 0;
    if (v->type == V_NUM) return v->num;
    if (v->type == V_BOOL) return v->boolean;
    double d = 0;
    if (v->type == V_STR && numeric_text(v->str, &d)) return d;
    return 0;
}

static gboolean equalv(const Value *a, const Value *b) {
    if (a->type == V_NUM && b->type == V_NUM) return a->num == b->num;
    if (a->type == V_BOOL && b->type == V_BOOL) return a->boolean == b->boolean;
    if (a->type == V_STR && b->type == V_STR) return strcmp(a->str, b->str) == 0;
    if (a->type == V_NULL && b->type == V_NULL) return TRUE;
    char *x = value_string(a), *y = value_string(b);
    gboolean r = strcmp(x, y) == 0;
    g_free(x);
    g_free(y);
    return r;
}

static int compare_values(const Value *a, const Value *b) {
    double x = 0, y = 0;
    if (a->type == V_STR && b->type == V_STR && (!numeric_text(a->str, &x) || !numeric_text(b->str, &y)))
        return strcmp(a->str, b->str);
    x = number(a);
    y = number(b);
    return (x > y) - (x < y);
}

static gint cmp_values(gconstpointer pa, gconstpointer pb) {
    return compare_values(*(Value *const *)pa, *(Value *const *)pb);
}

static Value *index_ptr(const Value *c, const Value *k) {
    if (!c || !k) return NULL;
    if (c->type == V_LIST) {
        int i = (int)number(k) - 1;
        return (i >= 0 && (guint)i < c->list->len) ? g_ptr_array_index(c->list, i) : NULL;
    }
    if (c->type == V_DICT) {
        char *s = value_string(k);
        Value *v = g_hash_table_lookup(c->dict, s);
        g_free(s);
        return v;
    }
    return NULL;
}

static Scope *scope_new(Scope *parent) {
    Scope *s = g_new0(Scope, 1);
    s->vars = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, (GDestroyNotify)val_free);
    s->parent = parent;
    return s;
}

static void scope_free(Scope *s) {
    if (!s) return;
    g_hash_table_destroy(s->vars);
    g_free(s);
}

static Value *lookup(Interpreter *I, const char *name) {
    for (Scope *s = I->scope; s; s = s->parent) {
        Value *v = g_hash_table_lookup(s->vars, name);
        if (v) return v;
    }
    return g_hash_table_lookup(I->globals, name);
}

static void set_var(Interpreter *I, const char *name, Value *v, gboolean local) {
    if (!local) {
        for (Scope *s = I->scope; s; s = s->parent) {
            if (g_hash_table_contains(s->vars, name)) {
                g_hash_table_replace(s->vars, g_strdup(name), v);
                return;
            }
        }
        g_hash_table_replace(I->globals, g_strdup(name), v);
        return;
    }
    g_hash_table_replace(I->scope->vars, g_strdup(name), v);
}

static Value *resolve_path(Interpreter *I, const char *path) {
    char **parts = g_strsplit(path, ".", -1);
    Value *cur = lookup(I, g_strstrip(parts[0]));
    for (int i = 1; cur && parts[i]; i++)
        cur = cur->type == V_DICT ? g_hash_table_lookup(cur->dict, g_strstrip(parts[i])) : NULL;
    g_strfreev(parts);
    return cur;
}

static void ws(Parser *p) {
    while (g_ascii_isspace(p->s[p->p])) p->p++;
}

static gboolean eat(Parser *p, const char *x) {
    ws(p);
    size_t n = strlen(x);
    if (strncmp(p->s + p->p, x, n)) return FALSE;
    p->p += n;
    return TRUE;
}

static gboolean eat_word(Parser *p, const char *x) {
    ws(p);
    size_t n = strlen(x);
    if (strncmp(p->s + p->p, x, n)) return FALSE;
    if (word_char(x[n - 1]) && word_char(p->s[p->p + n])) return FALSE;
    p->p += n;
    return TRUE;
}

static char *ident(Parser *p) {
    ws(p);
    size_t a = p->p;
    char c = p->s[a];
    if (!(g_ascii_isalpha(c) || c == '_' || (unsigned char)c >= 0x80)) return NULL;
    while (word_char(p->s[p->p])) p->p++;
    return g_strndup(p->s + a, p->p - a);
}

static Value *parse_string(Parser *p) {
    GString *s = g_string_new("");
    p->p++;
    while (p->s[p->p] && p->s[p->p] != '"') {
        char c = p->s[p->p++];
        if (c == '\\' && p->s[p->p]) {
            c = p->s[p->p++];
            if (c == 'n') c = '\n';
            else if (c == 't') c = '\t';
        }
        g_string_append_c(s, c);
    }
    if (p->s[p->p] == '"') p->p++;
    else solua_error(p->I, "texto sem aspas de fechamento.");
    Value *v = val_str(s->str);
    g_string_free(s, TRUE);
    return v;
}

static gboolean parse_call_args(Parser *p, GPtrArray *args) {
    if (eat(p, ")")) return TRUE;
    while (!p->I->error) {
        g_ptr_array_add(args, expr_or(p));
        if (eat(p, ")")) return TRUE;
        if (!eat(p, ",")) break;
    }
    solua_error(p->I, "esperado ',' ou ')' na chamada de função.");
    return FALSE;
}

static Value *parse_primary(Parser *p) {
    ws(p);
    char c = p->s[p->p];

    if (c == '"') return parse_string(p);

    if (c == '(') {
        p->p++;
        Value *v = expr_or(p);
        if (!eat(p, ")")) solua_error(p->I, "parêntese não fechado.");
        return v;
    }

    if (c == '[') {
        p->p++;
        Value *v = val_list();
        if (eat(p, "]")) return v;
        while (!p->I->error) {
            g_ptr_array_add(v->list, expr_or(p));
            if (eat(p, "]")) return v;
            if (!eat(p, ",")) break;
        }
        solua_error(p->I, "lista mal formada: esperado ',' ou ']'.");
        return v;
    }

    if (c == '{') {
        p->p++;
        Value *v = val_dict();
        if (eat(p, "}")) return v;
        while (!p->I->error) {
            ws(p);
            char *k;
            if (p->s[p->p] == '"') {
                Value *kv = parse_string(p);
                k = g_strdup(kv->str);
                val_free(kv);
            } else k = ident(p);
            if (!k || !eat(p, ":")) {
                g_free(k);
                break;
            }
            g_hash_table_replace(v->dict, k, expr_or(p));
            if (eat(p, "}")) return v;
            if (!eat(p, ",")) break;
        }
        solua_error(p->I, "dicionário mal formado: use {chave: valor, ...}.");
        return v;
    }

    if (g_ascii_isdigit(c) || (c == '.' && g_ascii_isdigit(p->s[p->p + 1]))) {
        char *end = NULL;
        double d = g_ascii_strtod(p->s + p->p, &end);
        p->p = end - p->s;
        return val_num(d);
    }

    char *n = ident(p);
    if (!n) {
        if (c) solua_error(p->I, "caractere inesperado '%c'.", c);
        else solua_error(p->I, "expressão incompleta.");
        return val_null();
    }

    if (!g_ascii_strcasecmp(n, "Verdadeiro") || !g_ascii_strcasecmp(n, "true")) { g_free(n); return val_bool(TRUE); }
    if (!g_ascii_strcasecmp(n, "Falso") || !g_ascii_strcasecmp(n, "false")) { g_free(n); return val_bool(FALSE); }
    if (!g_ascii_strcasecmp(n, "nulo") || !g_ascii_strcasecmp(n, "null")) { g_free(n); return val_null(); }

    ws(p);
    if (p->s[p->p] == '(') {
        p->p++;
        GPtrArray *args = g_ptr_array_new_with_free_func((GDestroyNotify)val_free);
        Value *r;
        if (parse_call_args(p, args)) r = call_named(p->I, n, args);
        else r = val_null();
        g_ptr_array_free(args, TRUE);
        g_free(n);
        return r;
    }

    Value *cur = lookup(p->I, n);
    if (!cur) {
        solua_error(p->I, "variável %s não foi declarada.", n);
        g_free(n);
        return val_null();
    }
    g_free(n);

    while (TRUE) {
        char ch = p->s[p->p];
        if (ch == '.' && (g_ascii_isalpha(p->s[p->p + 1]) || p->s[p->p + 1] == '_')) {
            p->p++;
            char *k = ident(p);
            cur = (cur && cur->type == V_DICT) ? g_hash_table_lookup(cur->dict, k) : NULL;
            g_free(k);
        } else if (ch == '[') {
            p->p++;
            Value *ix = expr_or(p);
            if (!eat(p, "]")) solua_error(p->I, "esperado ']'.");
            cur = index_ptr(cur, ix);
            val_free(ix);
        } else break;
    }
    return val_copy(cur);
}

static Value *parse_unary(Parser *p) {
    if (eat_word(p, "nao")) {
        Value *v = parse_unary(p);
        gboolean b = !truthy(v);
        val_free(v);
        return val_bool(b);
    }
    ws(p);
    if (p->s[p->p] == '-') {
        p->p++;
        Value *v = parse_unary(p);
        double n = -number(v);
        val_free(v);
        return val_num(n);
    }
    return parse_primary(p);
}

static Value *parse_mul(Parser *p) {
    Value *l = parse_unary(p);
    while (TRUE) {
        char op;
        if (eat(p, "*")) op = '*';
        else if (eat(p, "/")) op = '/';
        else if (eat(p, "%")) op = '%';
        else break;
        Value *r = parse_unary(p);
        double a = number(l), b = number(r), x = 0;
        if (op == '*') x = a * b;
        else if (b == 0) solua_error(p->I, "divisão por zero.");
        else x = op == '/' ? a / b : fmod(a, b);
        val_free(l);
        val_free(r);
        l = val_num(x);
    }
    return l;
}

static Value *parse_add(Parser *p) {
    Value *l = parse_mul(p);
    while (TRUE) {
        gboolean plus = eat(p, "+");
        if (!plus && !eat(p, "-")) break;
        Value *r = parse_mul(p);
        Value *res;
        if (plus && (l->type == V_STR || r->type == V_STR)) {
            char *a = value_string(l), *b = value_string(r);
            char *j = g_strconcat(a, b, NULL);
            res = val_str(j);
            g_free(a);
            g_free(b);
            g_free(j);
        } else if (plus && l->type == V_LIST && r->type == V_LIST) {
            res = val_copy(l);
            for (guint i = 0; i < r->list->len; i++)
                g_ptr_array_add(res->list, val_copy(g_ptr_array_index(r->list, i)));
        } else {
            res = val_num(plus ? number(l) + number(r) : number(l) - number(r));
        }
        val_free(l);
        val_free(r);
        l = res;
    }
    return l;
}

static Value *parse_cmp(Parser *p) {
    Value *l = parse_add(p);
    while (TRUE) {
        int op;
        if (eat_word(p, "diferente")) op = 0;
        else if (eat_word(p, "menos+")) op = 1;
        else if (eat_word(p, "mais+")) op = 2;
        else if (eat_word(p, "menos")) op = 3;
        else if (eat_word(p, "mais")) op = 4;
        else if (eat_word(p, "igual")) op = 5;
        else break;
        Value *r = parse_add(p);
        gboolean b;
        switch (op) {
        case 0: b = !equalv(l, r); break;
        case 1: b = compare_values(l, r) <= 0; break;
        case 2: b = compare_values(l, r) >= 0; break;
        case 3: b = compare_values(l, r) < 0; break;
        case 4: b = compare_values(l, r) > 0; break;
        default: b = equalv(l, r); break;
        }
        val_free(l);
        val_free(r);
        l = val_bool(b);
    }
    return l;
}

static Value *expr_and(Parser *p) {
    Value *l = parse_cmp(p);
    while (eat_word(p, "e")) {
        Value *r = parse_cmp(p);
        gboolean b = truthy(l) && truthy(r);
        val_free(l);
        val_free(r);
        l = val_bool(b);
    }
    return l;
}

static Value *expr_or(Parser *p) {
    Value *l = expr_and(p);
    while (eat_word(p, "ou")) {
        Value *r = expr_and(p);
        gboolean b = truthy(l) || truthy(r);
        val_free(l);
        val_free(r);
        l = val_bool(b);
    }
    return l;
}

static Value *eval(Interpreter *I, const char *s) {
    while (g_ascii_isspace(*s)) s++;
    if (!*s) return val_null();
    Parser p = {s, 0, I};
    Value *v = expr_or(&p);
    ws(&p);
    if (p.s[p.p] && !I->error) solua_error(I, "trecho inesperado '%s'.", p.s + p.p);
    return v;
}

static Value *v_at(GPtrArray *a, guint i) { return i < a->len ? g_ptr_array_index(a, i) : NULL; }
static char *v_str(GPtrArray *a, guint i) { return value_string(v_at(a, i)); }
static double v_num(GPtrArray *a, guint i, double def) {
    Value *v = v_at(a, i);
    return v ? number(v) : def;
}

#define BI(name) static Value *name(G_GNUC_UNUSED Interpreter *I, GPtrArray *a)

BI(bi_maiusculo) {
    char *s = v_str(a, 0), *r = g_utf8_strup(s, -1);
    Value *v = val_str(r);
    g_free(s);
    g_free(r);
    return v;
}

BI(bi_minusculo) {
    char *s = v_str(a, 0), *r = g_utf8_strdown(s, -1);
    Value *v = val_str(r);
    g_free(s);
    g_free(r);
    return v;
}

BI(bi_tamanho) {
    Value *x = v_at(a, 0);
    if (!x) return val_num(0);
    if (x->type == V_STR) return val_num((double)g_utf8_strlen(x->str, -1));
    if (x->type == V_LIST) return val_num(x->list->len);
    if (x->type == V_DICT) return val_num(g_hash_table_size(x->dict));
    return val_num(0);
}

BI(bi_aleatorio) {
    long lo, hi;
    if (a->len >= 2) { lo = (long)v_num(a, 0, 0); hi = (long)v_num(a, 1, 0); }
    else if (a->len == 1) { lo = 1; hi = (long)v_num(a, 0, 1); }
    else { lo = 0; hi = RAND_MAX; }
    if (hi < lo) { long t = lo; lo = hi; hi = t; }
    return val_num((double)(lo + (long)(rand() % (hi - lo + 1))));
}

BI(bi_item) {
    Value *c = v_at(a, 0), *k = v_at(a, 1);
    if (!c || !k) return val_null();
    if (c->type == V_STR) {
        glong n = g_utf8_strlen(c->str, -1);
        int i = (int)number(k);
        if (i < 1 || i > n) return val_null();
        char *p = g_utf8_offset_to_pointer(c->str, i - 1);
        char *t = g_strndup(p, g_utf8_next_char(p) - p);
        Value *v = val_str(t);
        g_free(t);
        return v;
    }
    return val_copy(index_ptr(c, k));
}

BI(bi_raiz) {
    double x = v_num(a, 0, 0);
    if (x < 0) { solua_error(I, "raiz de número negativo."); return val_null(); }
    return val_num(sqrt(x));
}

BI(bi_potencia) { return val_num(pow(v_num(a, 0, 0), v_num(a, 1, 1))); }

BI(bi_arredondar) {
    double m = pow(10, v_num(a, 1, 0));
    return val_num(round(v_num(a, 0, 0) * m) / m);
}

BI(bi_piso) { return val_num(floor(v_num(a, 0, 0))); }
BI(bi_teto) { return val_num(ceil(v_num(a, 0, 0))); }
BI(bi_absoluto) { return val_num(fabs(v_num(a, 0, 0))); }

static Value *extreme(GPtrArray *a, gboolean want_max) {
    GPtrArray *items = a;
    Value *first = v_at(a, 0);
    if (a->len == 1 && first && first->type == V_LIST) items = first->list;
    if (!items->len) return val_null();
    double best = number(g_ptr_array_index(items, 0));
    for (guint i = 1; i < items->len; i++) {
        double x = number(g_ptr_array_index(items, i));
        if (want_max ? x > best : x < best) best = x;
    }
    return val_num(best);
}

BI(bi_minimo) { return extreme(a, FALSE); }
BI(bi_maximo) { return extreme(a, TRUE); }
BI(bi_tempo) { return val_num(g_get_real_time() / 1e6); }

BI(bi_data) {
    char *fmt = a->len ? v_str(a, 0) : g_strdup("%d/%m/%Y %H:%M:%S");
    time_t t = time(NULL);
    struct tm tmv;
    localtime_r(&t, &tmv);
    char buf[256];
    size_t n = strftime(buf, sizeof buf, fmt, &tmv);
    g_free(fmt);
    return val_str(n ? buf : "");
}

BI(bi_contem) {
    Value *c = v_at(a, 0), *x = v_at(a, 1);
    gboolean found = FALSE;
    if (c && x) {
        if (c->type == V_STR) {
            char *s = value_string(x);
            found = strstr(c->str, s) != NULL;
            g_free(s);
        } else if (c->type == V_LIST) {
            for (guint i = 0; i < c->list->len && !found; i++)
                found = equalv(g_ptr_array_index(c->list, i), x);
        } else if (c->type == V_DICT) {
            char *s = value_string(x);
            found = g_hash_table_contains(c->dict, s);
            g_free(s);
        }
    }
    return val_bool(found);
}

BI(bi_dividir) {
    char *t = v_str(a, 0);
    char *sep = a->len > 1 ? v_str(a, 1) : g_strdup(" ");
    Value *l = val_list();
    if (!*sep) {
        for (const char *p = t; *p; p = g_utf8_next_char(p)) {
            char *ch = g_strndup(p, g_utf8_next_char(p) - p);
            g_ptr_array_add(l->list, val_str(ch));
            g_free(ch);
        }
    } else {
        char **parts = g_strsplit(t, sep, -1);
        for (char **q = parts; *q; q++) g_ptr_array_add(l->list, val_str(*q));
        g_strfreev(parts);
    }
    g_free(t);
    g_free(sep);
    return l;
}

BI(bi_juntar) {
    Value *l = v_at(a, 0);
    char *sep = a->len > 1 ? v_str(a, 1) : g_strdup("");
    GString *out = g_string_new("");
    if (l && l->type == V_LIST) {
        for (guint i = 0; i < l->list->len; i++) {
            if (i) g_string_append(out, sep);
            char *x = value_string(g_ptr_array_index(l->list, i));
            g_string_append(out, x);
            g_free(x);
        }
    }
    Value *v = val_str(out->str);
    g_string_free(out, TRUE);
    g_free(sep);
    return v;
}

BI(bi_substituir) {
    char *t = v_str(a, 0), *from = v_str(a, 1), *to = v_str(a, 2);
    Value *v;
    if (!*from) v = val_str(t);
    else {
        char **parts = g_strsplit(t, from, -1);
        char *r = g_strjoinv(to, parts);
        v = val_str(r);
        g_free(r);
        g_strfreev(parts);
    }
    g_free(t);
    g_free(from);
    g_free(to);
    return v;
}

BI(bi_ler_arquivo) {
    char *path = v_str(a, 0);
    gchar *data = NULL;
    Value *r;
    if (g_file_get_contents(path, &data, NULL, NULL)) {
        r = val_str(data);
        g_free(data);
    } else r = val_null();
    g_free(path);
    return r;
}

BI(bi_escrever_arquivo) {
    char *path = v_str(a, 0), *text = v_str(a, 1);
    gboolean ok = g_file_set_contents(path, text, -1, NULL);
    g_free(path);
    g_free(text);
    return val_bool(ok);
}

BI(bi_anexar_arquivo) {
    char *path = v_str(a, 0), *text = v_str(a, 1);
    FILE *f = fopen(path, "a");
    gboolean ok = f != NULL;
    if (f) {
        fputs(text, f);
        fclose(f);
    }
    g_free(path);
    g_free(text);
    return val_bool(ok);
}

BI(bi_existe_arquivo) {
    char *path = v_str(a, 0);
    gboolean ok = g_file_test(path, G_FILE_TEST_EXISTS);
    g_free(path);
    return val_bool(ok);
}

BI(bi_numero) {
    Value *v = v_at(a, 0);
    double d;
    if (!v) return val_null();
    if (v->type == V_NUM) return val_num(v->num);
    if (v->type == V_BOOL) return val_num(v->boolean);
    if (v->type == V_STR && numeric_text(v->str, &d)) return val_num(d);
    return val_null();
}

BI(bi_como_texto) {
    char *s = v_str(a, 0);
    Value *v = val_str(s);
    g_free(s);
    return v;
}

BI(bi_chaves) {
    Value *d = v_at(a, 0);
    Value *l = val_list();
    if (d && d->type == V_DICT) {
        GPtrArray *keys = sorted_keys(d);
        for (guint i = 0; i < keys->len; i++) g_ptr_array_add(l->list, val_str(g_ptr_array_index(keys, i)));
        g_ptr_array_free(keys, TRUE);
    }
    return l;
}

BI(bi_pegar) {
    char *id = v_str(a, 0);
    GtkWidget *w = g_hash_table_lookup(I->ui, id);
    Value *r = NULL;
    if (!w) solua_error(I, "elemento '%s' não existe.", id);
    else if (GTK_IS_ENTRY(w)) r = val_str(gtk_entry_get_text(GTK_ENTRY(w)));
    else if (GTK_IS_TOGGLE_BUTTON(w)) r = val_bool(gtk_toggle_button_get_active(GTK_TOGGLE_BUTTON(w)));
    else if (GTK_IS_LABEL(w)) r = val_str(gtk_label_get_text(GTK_LABEL(w)));
    else if (GTK_IS_LIST_BOX(w)) {
        GtkListBoxRow *row = gtk_list_box_get_selected_row(GTK_LIST_BOX(w));
        if (row) {
            GtkWidget *child = gtk_bin_get_child(GTK_BIN(row));
            if (GTK_IS_LABEL(child)) r = val_str(gtk_label_get_text(GTK_LABEL(child)));
        }
    }
    g_free(id);
    return r ? r : val_null();
}

static const struct { const char *name; BuiltinFn fn; } builtins[] = {
    {"maiusculo", bi_maiusculo}, {"minusculo", bi_minusculo}, {"tamanho", bi_tamanho},
    {"aleatorio", bi_aleatorio}, {"item", bi_item}, {"raiz", bi_raiz},
    {"potencia", bi_potencia}, {"arredondar", bi_arredondar}, {"piso", bi_piso},
    {"teto", bi_teto}, {"absoluto", bi_absoluto}, {"minimo", bi_minimo},
    {"maximo", bi_maximo}, {"tempo", bi_tempo}, {"data", bi_data},
    {"contem", bi_contem}, {"dividir", bi_dividir}, {"juntar", bi_juntar},
    {"substituir", bi_substituir}, {"ler_arquivo", bi_ler_arquivo},
    {"escrever_arquivo", bi_escrever_arquivo}, {"anexar_arquivo", bi_anexar_arquivo},
    {"existe_arquivo", bi_existe_arquivo}, {"numero", bi_numero},
    {"como_texto", bi_como_texto}, {"chaves", bi_chaves}, {"pegar", bi_pegar},
};

static char *strip_comment(const char *src) {
    gboolean q = FALSE;
    for (size_t i = 0; src[i]; i++) {
        if (src[i] == '"' && (i == 0 || src[i - 1] != '\\')) q = !q;
        if (q) continue;
        if (src[i] == '#') return g_strndup(src, i);
        if (src[i] == '-' && src[i + 1] == '-') return g_strndup(src, i);
    }
    return g_strdup(src);
}

static GPtrArray *split_args(const char *s) {
    GPtrArray *out = g_ptr_array_new_with_free_func(g_free);
    int depth = 0;
    gboolean quote = FALSE;
    size_t start = 0, i;
    for (i = 0; s[i]; i++) {
        char c = s[i];
        if (c == '"' && (i == 0 || s[i - 1] != '\\')) { quote = !quote; continue; }
        if (quote) continue;
        if (c == '(' || c == '[' || c == '{') depth++;
        else if (c == ')' || c == ']' || c == '}') depth--;
        else if (c == ',' && depth == 0) {
            g_ptr_array_add(out, g_strstrip(g_strndup(s + start, i - start)));
            start = i + 1;
        }
    }
    char *last = g_strstrip(g_strndup(s + start, i - start));
    if (*last) g_ptr_array_add(out, last);
    else g_free(last);
    return out;
}

static char *inner_args(const char *s, size_t skip) {
    char *x = g_strdup(s + skip);
    size_t n = strlen(x);
    if (n && x[n - 1] == ')') x[n - 1] = 0;
    return x;
}

static char *cut_entao(const char *s) {
    char *c = g_strdup(s);
    size_t n = strlen(c);
    if (g_str_has_suffix(c, " entao")) c[n - 6] = 0;
    return g_strstrip(c);
}

static gboolean opens_block(const char *s) {
    return g_str_has_prefix(s, "se ") || g_str_has_prefix(s, "enquanto ") ||
           g_str_has_prefix(s, "para ") || g_str_has_prefix(s, "funcao ") ||
           g_str_has_prefix(s, "janela(") || g_str_has_prefix(s, "janela ");
}

static gboolean scan_block(GPtrArray *lines, int start, int *end, GArray *marks) {
    int depth = 0;
    for (int i = start; i < (int)lines->len; i++) {
        const char *s = LINE_AT(lines, i)->text;
        if (opens_block(s)) depth++;
        else if (!strcmp(s, "fim")) {
            if (!depth) { *end = i; return TRUE; }
            depth--;
        } else if (!depth && marks && (!strcmp(s, "senao") || g_str_has_prefix(s, "senao se ")))
            g_array_append_val(marks, i);
    }
    return FALSE;
}

static void function_free(gpointer p) {
    Function *f = p;
    g_ptr_array_free(f->params, TRUE);
    g_free(f);
}

static void line_free(gpointer p) {
    Line *l = p;
    g_free(l->text);
    g_free(l);
}

static void define_functions(Interpreter *I, GPtrArray *lines) {
    for (int i = 0; i < (int)lines->len; i++) {
        Line *ln = LINE_AT(lines, i);
        if (!g_str_has_prefix(ln->text, "funcao ")) continue;
        I->line = ln;
        const char *head = ln->text + 7;
        const char *lp = strchr(head, '(');
        const char *rp = lp ? strrchr(lp, ')') : NULL;
        int end;
        if (!lp || !rp) { solua_error(I, "declaração de função inválida."); return; }
        if (!scan_block(lines, i + 1, &end, NULL)) { solua_error(I, "função sem 'fim'."); return; }
        Function *f = g_new0(Function, 1);
        char *params = g_strndup(lp + 1, rp - lp - 1);
        f->params = split_args(params);
        g_free(params);
        f->lines = lines;
        f->from = i + 1;
        f->to = end;
        g_hash_table_replace(I->functions, g_strstrip(g_strndup(head, lp - head)), f);
        i = end;
    }
}

static Value *call_user(Interpreter *I, const char *name, GPtrArray *args) {
    Function *f = g_hash_table_lookup(I->functions, name);
    if (!f) { solua_error(I, "função %s não foi declarada.", name); return val_null(); }
    if (I->depth >= MAX_DEPTH) { solua_error(I, "recursão profunda demais em %s.", name); return val_null(); }
    Scope *old = I->scope;
    Scope *sc = scope_new(old);
    I->scope = sc;
    for (guint i = 0; i < f->params->len; i++) {
        Value *v = i < args->len ? val_copy(g_ptr_array_index(args, i)) : val_null();
        g_hash_table_replace(sc->vars, g_strdup(g_ptr_array_index(f->params, i)), v);
    }
    Line *saved = I->line;
    I->depth++;
    ExecResult r = execute_range(I, f->lines, f->from, f->to);
    I->depth--;
    I->line = saved;
    I->scope = old;
    scope_free(sc);
    if (r.flow == FLOW_RETURN && r.value) return r.value;
    val_free(r.value);
    return val_null();
}

static Value *call_named(Interpreter *I, const char *name, GPtrArray *args) {
    for (guint i = 0; i < G_N_ELEMENTS(builtins); i++)
        if (!strcmp(builtins[i].name, name)) return builtins[i].fn(I, args);
    return call_user(I, name, args);
}

static gboolean invoke(Interpreter *I, const char *name) {
    GPtrArray *none = g_ptr_array_new();
    Value *r = call_user(I, name, none);
    g_ptr_array_free(none, TRUE);
    gboolean keep = !(r->type == V_BOOL && !r->boolean);
    val_free(r);
    if (I->error) {
        I->error = FALSE;
        return FALSE;
    }
    return keep;
}

static Callback *callback_new(Interpreter *I, const char *name) {
    Callback *cb = g_new0(Callback, 1);
    cb->I = I;
    cb->name = g_strdup(name);
    return cb;
}

static void callback_destroy(gpointer data) {
    Callback *cb = data;
    g_free(cb->name);
    g_free(cb);
}

static void callback_closure_destroy(gpointer data, GClosure *closure) {
    (void)closure;
    callback_destroy(data);
}

static void ensure_gtk(Interpreter *I) {
    if (I->gtk_started) return;
    gtk_init(NULL, NULL);
    I->gtk_started = TRUE;
}

static void window_destroy_cb(GtkWidget *widget, gpointer data) {
    (void)widget;
    Interpreter *I = data;
    I->window = NULL;
    I->box = NULL;
    g_hash_table_remove_all(I->ui);
    if (gtk_main_level() > 0) gtk_main_quit();
    else exit(0);
}

static gboolean create_window(Interpreter *I, const char *args) {
    if (I->window) { solua_error(I, "já existe uma janela aberta."); return FALSE; }
    GPtrArray *a = split_args(args);
    if (a->len < 3) {
        solua_error(I, "uso: janela(titulo, largura, altura) entao");
        g_ptr_array_free(a, TRUE);
        return FALSE;
    }
    Value *t = eval(I, g_ptr_array_index(a, 0));
    Value *w = eval(I, g_ptr_array_index(a, 1));
    Value *h = eval(I, g_ptr_array_index(a, 2));
    g_ptr_array_free(a, TRUE);
    char *title = value_string(t);
    int width = (int)number(w), height = (int)number(h);
    val_free(t);
    val_free(w);
    val_free(h);
    if (I->error) { g_free(title); return FALSE; }
    ensure_gtk(I);
    I->window = gtk_window_new(GTK_WINDOW_TOPLEVEL);
    gtk_window_set_title(GTK_WINDOW(I->window), title);
    gtk_window_set_default_size(GTK_WINDOW(I->window), width, height);
    I->box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 6);
    gtk_container_set_border_width(GTK_CONTAINER(I->box), 8);
    gtk_container_add(GTK_CONTAINER(I->window), I->box);
    g_signal_connect(I->window, "destroy", G_CALLBACK(window_destroy_cb), I);
    gtk_widget_show_all(I->window);
    g_free(title);
    return TRUE;
}

static gboolean need_window(Interpreter *I) {
    if (I->window) return TRUE;
    solua_error(I, "nenhuma janela aberta; use janela(...) antes.");
    return FALSE;
}

static void paint(GtkWidget *w, const char *fg, const char *bg) {
    GdkRGBA c;
    if (fg && *fg && gdk_rgba_parse(&c, fg)) gtk_widget_override_color(w, GTK_STATE_FLAG_NORMAL, &c);
    if (bg && *bg && gdk_rgba_parse(&c, bg)) gtk_widget_override_background_color(w, GTK_STATE_FLAG_NORMAL, &c);
}

static void register_widget(Interpreter *I, const char *id, GtkWidget *w) {
    if (id && *id) g_hash_table_replace(I->ui, g_strdup(id), g_object_ref(w));
}

static void pack(Interpreter *I, GtkWidget *w, gboolean expand) {
    gtk_box_pack_start(GTK_BOX(I->box), w, expand, expand, 5);
    gtk_widget_show_all(w);
}

static char *eval_str(Interpreter *I, GPtrArray *a, guint i) {
    if (i >= a->len) return NULL;
    Value *v = eval(I, g_ptr_array_index(a, i));
    char *s = value_string(v);
    val_free(v);
    return s;
}

static double eval_num(Interpreter *I, GPtrArray *a, guint i, double def) {
    if (i >= a->len) return def;
    Value *v = eval(I, g_ptr_array_index(a, i));
    double d = number(v);
    val_free(v);
    return d;
}

static void clear_screen(void) {
    printf("\033[2J\033[H");
    fflush(stdout);
}

static gboolean wait_done(gpointer loop) {
    g_main_loop_quit(loop);
    return G_SOURCE_REMOVE;
}

static void solua_wait(double seconds) {
    if (seconds <= 0) return;
    GMainLoop *loop = g_main_loop_new(NULL, FALSE);
    g_timeout_add((guint)(seconds * 1000.0), wait_done, loop);
    g_main_loop_run(loop);
    g_main_loop_unref(loop);
}

static void h_escrever(Interpreter *I, GPtrArray *a) {
    GString *out = g_string_new("");
    for (guint i = 0; i < a->len; i++) {
        Value *v = eval(I, g_ptr_array_index(a, i));
        if (I->error) {
            val_free(v);
            g_string_free(out, TRUE);
            return;
        }
        char *x = value_string(v);
        if (i) g_string_append_c(out, ' ');
        g_string_append(out, x);
        g_free(x);
        val_free(v);
    }
    puts(out->str);
    g_string_free(out, TRUE);
}

static void h_esperar(Interpreter *I, GPtrArray *a) {
    double s = eval_num(I, a, 0, 0);
    if (!I->error) solua_wait(s);
}

static void h_ler(Interpreter *I, GPtrArray *a) {
    if (!a->len) { solua_error(I, "uso: ler(variavel, \"pergunta\")"); return; }
    const char *name = g_ptr_array_index(a, 0);
    if (a->len > 1) {
        char *m = eval_str(I, a, 1);
        printf("%s", m);
        fflush(stdout);
        g_free(m);
    }
    char buf[4096];
    Value *v;
    if (fgets(buf, sizeof buf, stdin)) {
        buf[strcspn(buf, "\r\n")] = 0;
        double d;
        v = numeric_text(buf, &d) ? val_num(d) : val_str(buf);
    } else v = val_null();
    set_var(I, name, v, FALSE);
}

static Value *target(Interpreter *I, GPtrArray *a) {
    if (!a->len) { solua_error(I, "argumentos insuficientes."); return NULL; }
    Value *v = resolve_path(I, g_ptr_array_index(a, 0));
    if (!v) solua_error(I, "variável %s não foi declarada.", (char *)g_ptr_array_index(a, 0));
    return v;
}

static void h_adicionar(Interpreter *I, GPtrArray *a) {
    Value *v = a->len > 1 ? eval(I, g_ptr_array_index(a, 1)) : val_null();
    if (I->error) { val_free(v); return; }
    Value *t = target(I, a);
    if (!t) { val_free(v); return; }
    if (t->type != V_LIST) { solua_error(I, "adicionar só funciona com listas."); val_free(v); return; }
    g_ptr_array_add(t->list, v);
}

static void h_remover(Interpreter *I, GPtrArray *a) {
    Value *k = a->len > 1 ? eval(I, g_ptr_array_index(a, 1)) : val_null();
    Value *t = I->error ? NULL : target(I, a);
    if (t && t->type == V_LIST) {
        int i = (int)number(k) - 1;
        if (i < 0 || (guint)i >= t->list->len) solua_error(I, "índice fora do intervalo.");
        else g_ptr_array_remove_index(t->list, i);
    } else if (t && t->type == V_DICT) {
        char *s = value_string(k);
        g_hash_table_remove(t->dict, s);
        g_free(s);
    } else if (t) solua_error(I, "remover só funciona com listas e dicionários.");
    val_free(k);
}

static void h_ordenar(Interpreter *I, GPtrArray *a) {
    Value *t = target(I, a);
    if (!t) return;
    if (t->type != V_LIST) { solua_error(I, "ordenar só funciona com listas."); return; }
    g_ptr_array_sort(t->list, cmp_values);
}

static void h_inverter(Interpreter *I, GPtrArray *a) {
    Value *t = target(I, a);
    if (!t) return;
    if (t->type != V_LIST) { solua_error(I, "inverter só funciona com listas."); return; }
    for (guint i = 0, j = t->list->len; i + 1 < j; i++, j--) {
        gpointer tmp = t->list->pdata[i];
        t->list->pdata[i] = t->list->pdata[j - 1];
        t->list->pdata[j - 1] = tmp;
    }
}

static void h_colocar(Interpreter *I, GPtrArray *a) {
    Value *k = a->len > 1 ? eval(I, g_ptr_array_index(a, 1)) : val_null();
    Value *val = a->len > 2 ? eval(I, g_ptr_array_index(a, 2)) : val_null();
    Value *t = I->error ? NULL : target(I, a);
    if (t && t->type == V_LIST) {
        int i = (int)number(k);
        if (i == (int)t->list->len + 1) {
            g_ptr_array_add(t->list, val);
            val = NULL;
        } else if (i >= 1 && i <= (int)t->list->len) {
            val_free(t->list->pdata[i - 1]);
            t->list->pdata[i - 1] = val;
            val = NULL;
        } else solua_error(I, "índice fora do intervalo.");
    } else if (t && t->type == V_DICT) {
        g_hash_table_replace(t->dict, value_string(k), val);
        val = NULL;
    } else if (t) solua_error(I, "colocar só funciona com listas e dicionários.");
    val_free(k);
    val_free(val);
}

static GPtrArray *load_lines(const char *path) {
    gchar *data = NULL;
    if (!g_file_get_contents(path, &data, NULL, NULL)) return NULL;
    const char *fname = g_intern_string(path);
    GPtrArray *out = g_ptr_array_new_with_free_func(line_free);
    char **raw = g_strsplit(data, "\n", -1);
    GString *pending = g_string_new("");
    int depth = 0, start = 0;

    for (int i = 0; raw[i]; i++) {
        char *clean = strip_comment(raw[i]);
        char *t = g_strstrip(clean);
        if (!*t) { g_free(clean); continue; }
        if (!pending->len) start = i + 1;
        else g_string_append_c(pending, ' ');
        g_string_append(pending, t);
        gboolean quote = FALSE;
        for (const char *c = t; *c; c++) {
            if (*c == '"' && (c == t || c[-1] != '\\')) quote = !quote;
            else if (!quote) {
                if (*c == '(' || *c == '[' || *c == '{') depth++;
                else if (*c == ')' || *c == ']' || *c == '}') depth--;
            }
        }
        g_free(clean);
        if (depth <= 0) {
            Line *ln = g_new0(Line, 1);
            ln->text = g_strdup(pending->str);
            ln->num = start;
            ln->file = fname;
            g_ptr_array_add(out, ln);
            g_string_set_size(pending, 0);
            depth = 0;
        }
    }
    if (pending->len) {
        Line *ln = g_new0(Line, 1);
        ln->text = g_strdup(pending->str);
        ln->num = start;
        ln->file = fname;
        g_ptr_array_add(out, ln);
    }
    g_string_free(pending, TRUE);
    g_strfreev(raw);
    g_free(data);
    return out;
}

static void h_importar(Interpreter *I, GPtrArray *a) {
    char *name = eval_str(I, a, 0);
    if (I->error) { g_free(name); return; }
    if (!name || !*name) {
        solua_error(I, "uso: importar(\"arquivo.soll\")");
        g_free(name);
        return;
    }
    char *file = g_str_has_suffix(name, ".soll") ? g_strdup(name) : g_strconcat(name, ".soll", NULL);
    char *path;
    if (g_path_is_absolute(file)) path = g_strdup(file);
    else {
        char *dir = g_path_get_dirname(I->line->file);
        path = g_build_filename(dir, file, NULL);
        g_free(dir);
    }
    char *canon = g_canonicalize_filename(path, NULL);
    if (!g_hash_table_contains(I->imported, canon)) {
        GPtrArray *lines = load_lines(path);
        if (!lines) solua_error(I, "módulo '%s' não encontrado.", name);
        else {
            g_hash_table_add(I->imported, g_strdup(canon));
            g_ptr_array_add(I->sources, lines);
            Line *saved = I->line;
            define_functions(I, lines);
            if (!I->error) {
                Scope *old = I->scope;
                I->scope = scope_new(NULL);
                ExecResult r = execute_range(I, lines, 0, lines->len);
                val_free(r.value);
                scope_free(I->scope);
                I->scope = old;
            }
            I->line = saved;
        }
    }
    g_free(canon);
    g_free(path);
    g_free(file);
    g_free(name);
}

static void h_fechar(Interpreter *I, GPtrArray *a) {
    (void)a;
    if (I->window) gtk_widget_destroy(I->window);
}

static gboolean on_key(GtkWidget *w, GdkEventKey *e, gpointer data) {
    (void)w;
    Callback *cb = data;
    const char *name = gdk_keyval_name(e->keyval);
    set_var(cb->I, "tecla", val_str(name ? name : ""), FALSE);
    invoke(cb->I, cb->name);
    return FALSE;
}

static void h_ao_tecla(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *fn = eval_str(I, a, 0);
    if (!fn) { solua_error(I, "uso: ao_tecla(\"funcao\")"); return; }
    g_signal_connect_data(I->window, "key-press-event", G_CALLBACK(on_key), callback_new(I, fn), callback_closure_destroy, 0);
    g_free(fn);
}

static gboolean on_canvas_click(GtkWidget *w, GdkEventButton *e, gpointer data) {
    (void)w;
    Callback *cb = data;
    set_var(cb->I, "mouse_x", val_num(e->x), FALSE);
    set_var(cb->I, "mouse_y", val_num(e->y), FALSE);
    invoke(cb->I, cb->name);
    return TRUE;
}

static void h_ao_clique(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0), *fn = eval_str(I, a, 1);
    GtkWidget *w = id ? g_hash_table_lookup(I->ui, id) : NULL;
    if (!w || !fn) solua_error(I, "uso: ao_clique(\"id_tela\", \"funcao\")");
    else {
        gtk_widget_add_events(w, GDK_BUTTON_PRESS_MASK);
        g_signal_connect_data(w, "button-press-event", G_CALLBACK(on_canvas_click), callback_new(I, fn), callback_closure_destroy, 0);
    }
    g_free(id);
    g_free(fn);
}

static gboolean timer_cb(gpointer data) {
    Callback *cb = data;
    return invoke(cb->I, cb->name) ? G_SOURCE_CONTINUE : G_SOURCE_REMOVE;
}

static void h_a_cada(Interpreter *I, GPtrArray *a) {
    double sec = eval_num(I, a, 0, 1);
    char *fn = eval_str(I, a, 1);
    if (I->error || !fn) {
        solua_error(I, "uso: a_cada(segundos, \"funcao\")");
        g_free(fn);
        return;
    }
    ensure_gtk(I);
    guint ms = sec < 0.001 ? 1 : (guint)(sec * 1000.0);
    g_timeout_add_full(G_PRIORITY_DEFAULT, ms, timer_cb, callback_new(I, fn), callback_destroy);
    g_free(fn);
}

static void h_texto(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *v[4] = {NULL, NULL, NULL, NULL};
    guint n = MIN(a->len, 4u);
    for (guint i = 0; i < n; i++) v[i] = eval_str(I, a, i);
    char *id = NULL, *text = NULL, *fg = NULL, *bg = NULL;
    GdkRGBA probe;
    gboolean has_id = n > 0 && g_str_has_prefix(v[0], "id_");
    if (n >= 4) { id = v[0]; text = v[1]; fg = v[2]; bg = v[3]; }
    else if (n == 3) {
        if (!has_id && gdk_rgba_parse(&probe, v[1]) && gdk_rgba_parse(&probe, v[2])) { text = v[0]; fg = v[1]; bg = v[2]; }
        else { id = v[0]; text = v[1]; fg = v[2]; }
    } else if (n == 2) {
        if (!has_id && gdk_rgba_parse(&probe, v[1])) { text = v[0]; fg = v[1]; }
        else { id = v[0]; text = v[1]; }
    } else if (n == 1) text = v[0];
    GtkWidget *l = gtk_label_new(text ? text : "");
    paint(l, fg, bg);
    register_widget(I, id, l);
    pack(I, l, FALSE);
    for (guint i = 0; i < n; i++) g_free(v[i]);
}

static void h_caixa_texto(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0), *bg = eval_str(I, a, 1), *fg = eval_str(I, a, 2);
    GtkWidget *w = gtk_entry_new();
    paint(w, fg, bg);
    register_widget(I, id, w);
    pack(I, w, FALSE);
    g_free(id);
    g_free(bg);
    g_free(fg);
}

static void on_button(GtkButton *b, gpointer data) {
    (void)b;
    Callback *cb = data;
    if (!strcmp(cb->name, "sair")) {
        if (cb->I->window) gtk_widget_destroy(cb->I->window);
        return;
    }
    invoke(cb->I, cb->name);
}

static void h_botao(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *label = eval_str(I, a, 0), *act = eval_str(I, a, 1);
    char *bg = eval_str(I, a, 2), *fg = eval_str(I, a, 3);
    if (!label || !act) solua_error(I, "uso: botao(rotulo, \"funcao\"[, fundo, texto])");
    else {
        GtkWidget *w = gtk_button_new_with_label(label);
        paint(w, fg, bg);
        if (*act) g_signal_connect_data(w, "clicked", G_CALLBACK(on_button), callback_new(I, act), callback_closure_destroy, 0);
        pack(I, w, FALSE);
    }
    g_free(label);
    g_free(act);
    g_free(bg);
    g_free(fg);
}

static void on_toggled(GtkToggleButton *b, gpointer data) {
    (void)b;
    Callback *cb = data;
    invoke(cb->I, cb->name);
}

static void h_caixa_marcar(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0), *label = eval_str(I, a, 1), *act = eval_str(I, a, 2);
    GtkWidget *w = gtk_check_button_new_with_label(label ? label : "");
    if (act && *act) g_signal_connect_data(w, "toggled", G_CALLBACK(on_toggled), callback_new(I, act), callback_closure_destroy, 0);
    register_widget(I, id, w);
    pack(I, w, FALSE);
    g_free(id);
    g_free(label);
    g_free(act);
}

static void h_imagem(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0), *path = eval_str(I, a, 1);
    int w = (int)eval_num(I, a, 2, 0), h = (int)eval_num(I, a, 3, 0);
    GError *err = NULL;
    GdkPixbuf *pb = NULL;
    if (path) pb = (w > 0 && h > 0) ? gdk_pixbuf_new_from_file_at_scale(path, w, h, TRUE, &err)
                                    : gdk_pixbuf_new_from_file(path, &err);
    if (!pb) solua_error(I, "não foi possível carregar a imagem '%s'.", path ? path : "");
    else {
        GtkWidget *img = gtk_image_new_from_pixbuf(pb);
        g_object_unref(pb);
        register_widget(I, id, img);
        pack(I, img, FALSE);
    }
    g_clear_error(&err);
    g_free(id);
    g_free(path);
}

static void fill_list(GtkWidget *lb, const Value *items) {
    if (!items || items->type != V_LIST) return;
    for (guint i = 0; i < items->list->len; i++) {
        char *t = value_string(g_ptr_array_index(items->list, i));
        GtkWidget *label = gtk_label_new(t);
        gtk_widget_set_halign(label, GTK_ALIGN_START);
        gtk_list_box_insert(GTK_LIST_BOX(lb), label, -1);
        g_free(t);
    }
}

static void h_lista_caixa(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0);
    Value *items = a->len > 1 ? eval(I, g_ptr_array_index(a, 1)) : val_null();
    int height = (int)eval_num(I, a, 2, 120);
    GtkWidget *lb = gtk_list_box_new();
    fill_list(lb, items);
    GtkWidget *sw = gtk_scrolled_window_new(NULL, NULL);
    gtk_scrolled_window_set_min_content_height(GTK_SCROLLED_WINDOW(sw), height);
    gtk_container_add(GTK_CONTAINER(sw), lb);
    register_widget(I, id, lb);
    pack(I, sw, TRUE);
    val_free(items);
    g_free(id);
}

static void h_atualizar_texto(Interpreter *I, GPtrArray *a) {
    char *id = eval_str(I, a, 0), *text = eval_str(I, a, 1);
    GtkWidget *w = id ? g_hash_table_lookup(I->ui, id) : NULL;
    if (!w) solua_error(I, "elemento '%s' não existe.", id ? id : "");
    else if (GTK_IS_LABEL(w)) gtk_label_set_text(GTK_LABEL(w), text ? text : "");
    else if (GTK_IS_ENTRY(w)) gtk_entry_set_text(GTK_ENTRY(w), text ? text : "");
    g_free(id);
    g_free(text);
}

static void h_atualizar_lista(Interpreter *I, GPtrArray *a) {
    char *id = eval_str(I, a, 0);
    Value *items = a->len > 1 ? eval(I, g_ptr_array_index(a, 1)) : val_null();
    GtkWidget *w = id ? g_hash_table_lookup(I->ui, id) : NULL;
    if (!w || !GTK_IS_LIST_BOX(w)) solua_error(I, "lista '%s' não existe.", id ? id : "");
    else {
        gtk_container_foreach(GTK_CONTAINER(w), (GtkCallback)gtk_widget_destroy, NULL);
        fill_list(w, items);
        gtk_widget_show_all(w);
    }
    val_free(items);
    g_free(id);
}

static void canvas_free(gpointer data) {
    Canvas *c = data;
    for (guint i = 0; i < c->cmds->len; i++) g_free(g_array_index(c->cmds, Cmd, i).text);
    g_array_free(c->cmds, TRUE);
    g_free(c);
}

static gboolean canvas_draw(GtkWidget *w, cairo_t *cr, gpointer unused) {
    (void)unused;
    Canvas *c = g_object_get_data(G_OBJECT(w), "solua-canvas");
    if (!c) return FALSE;
    gdk_cairo_set_source_rgba(cr, &c->bg);
    cairo_paint(cr);
    for (guint i = 0; i < c->cmds->len; i++) {
        Cmd *m = &g_array_index(c->cmds, Cmd, i);
        gdk_cairo_set_source_rgba(cr, &m->color);
        switch (m->kind) {
        case C_RECT:
            cairo_rectangle(cr, m->x, m->y, m->w, m->h);
            cairo_fill(cr);
            break;
        case C_CIRCLE:
            cairo_arc(cr, m->x, m->y, m->w, 0, 2 * G_PI);
            cairo_fill(cr);
            break;
        case C_LINE:
            cairo_set_line_width(cr, m->size);
            cairo_move_to(cr, m->x, m->y);
            cairo_line_to(cr, m->w, m->h);
            cairo_stroke(cr);
            break;
        default:
            cairo_set_font_size(cr, m->size);
            cairo_move_to(cr, m->x, m->y);
            cairo_show_text(cr, m->text ? m->text : "");
            break;
        }
    }
    return FALSE;
}

static void h_tela(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0);
    int w = (int)eval_num(I, a, 1, 300), h = (int)eval_num(I, a, 2, 200);
    char *bg = a->len > 3 ? eval_str(I, a, 3) : NULL;
    Canvas *c = g_new0(Canvas, 1);
    c->cmds = g_array_new(FALSE, TRUE, sizeof(Cmd));
    if (!bg || !gdk_rgba_parse(&c->bg, bg)) gdk_rgba_parse(&c->bg, "white");
    GtkWidget *area = gtk_drawing_area_new();
    gtk_widget_set_size_request(area, w, h);
    gtk_widget_set_halign(area, GTK_ALIGN_START);
    g_object_set_data_full(G_OBJECT(area), "solua-canvas", c, canvas_free);
    g_signal_connect(area, "draw", G_CALLBACK(canvas_draw), NULL);
    register_widget(I, id, area);
    pack(I, area, FALSE);
    g_free(id);
    g_free(bg);
}

static void canvas_add(Interpreter *I, GPtrArray *a, int kind) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0);
    GtkWidget *w = id ? g_hash_table_lookup(I->ui, id) : NULL;
    Canvas *c = (w && GTK_IS_DRAWING_AREA(w)) ? g_object_get_data(G_OBJECT(w), "solua-canvas") : NULL;
    if (!c) {
        solua_error(I, "tela '%s' não existe.", id ? id : "");
        g_free(id);
        return;
    }
    g_free(id);
    Cmd cmd = {0};
    cmd.kind = kind;
    cmd.x = eval_num(I, a, 1, 0);
    cmd.y = eval_num(I, a, 2, 0);
    guint ci;
    switch (kind) {
    case C_RECT:
        cmd.w = eval_num(I, a, 3, 0);
        cmd.h = eval_num(I, a, 4, 0);
        ci = 5;
        break;
    case C_CIRCLE:
        cmd.w = eval_num(I, a, 3, 0);
        ci = 4;
        break;
    case C_LINE:
        cmd.w = eval_num(I, a, 3, 0);
        cmd.h = eval_num(I, a, 4, 0);
        cmd.size = eval_num(I, a, 6, 1);
        ci = 5;
        break;
    default:
        cmd.text = eval_str(I, a, 3);
        cmd.size = eval_num(I, a, 5, 14);
        ci = 4;
        break;
    }
    char *col = eval_str(I, a, ci);
    if (!col) gdk_rgba_parse(&cmd.color, "black");
    else if (!gdk_rgba_parse(&cmd.color, col)) {
        solua_error(I, "cor inválida: %s", col);
        g_free(cmd.text);
        g_free(col);
        return;
    }
    g_free(col);
    g_array_append_val(c->cmds, cmd);
    gtk_widget_queue_draw(w);
}

static void h_desenhar_retangulo(Interpreter *I, GPtrArray *a) { canvas_add(I, a, C_RECT); }
static void h_desenhar_circulo(Interpreter *I, GPtrArray *a) { canvas_add(I, a, C_CIRCLE); }
static void h_desenhar_linha(Interpreter *I, GPtrArray *a) { canvas_add(I, a, C_LINE); }
static void h_desenhar_texto(Interpreter *I, GPtrArray *a) { canvas_add(I, a, C_TEXT); }

static void h_limpar_tela(Interpreter *I, GPtrArray *a) {
    if (!need_window(I)) return;
    char *id = eval_str(I, a, 0), *bg = a->len > 1 ? eval_str(I, a, 1) : NULL;
    GtkWidget *w = id ? g_hash_table_lookup(I->ui, id) : NULL;
    Canvas *c = (w && GTK_IS_DRAWING_AREA(w)) ? g_object_get_data(G_OBJECT(w), "solua-canvas") : NULL;
    if (!c) solua_error(I, "tela '%s' não existe.", id ? id : "");
    else {
        for (guint i = 0; i < c->cmds->len; i++) g_free(g_array_index(c->cmds, Cmd, i).text);
        g_array_set_size(c->cmds, 0);
        if (bg) gdk_rgba_parse(&c->bg, bg);
        gtk_widget_queue_draw(w);
    }
    g_free(id);
    g_free(bg);
}

static const struct { const char *prefix; StmtFn fn; } statements[] = {
    {"escrever(", h_escrever}, {"esperar(", h_esperar}, {"ler(", h_ler},
    {"adicionar(", h_adicionar}, {"remover(", h_remover}, {"ordenar(", h_ordenar},
    {"inverter(", h_inverter}, {"colocar(", h_colocar}, {"importar(", h_importar},
    {"fechar(", h_fechar}, {"ao_tecla(", h_ao_tecla}, {"ao_clique(", h_ao_clique},
    {"a_cada(", h_a_cada}, {"texto(", h_texto}, {"caixa_texto(", h_caixa_texto},
    {"botao(", h_botao}, {"caixa_marcar(", h_caixa_marcar}, {"imagem(", h_imagem},
    {"lista_caixa(", h_lista_caixa}, {"tela(", h_tela},
    {"atualizar_texto(", h_atualizar_texto}, {"atualizar_lista(", h_atualizar_lista},
    {"desenhar_retangulo(", h_desenhar_retangulo}, {"desenhar_circulo(", h_desenhar_circulo},
    {"desenhar_linha(", h_desenhar_linha}, {"desenhar_texto(", h_desenhar_texto},
    {"limpar_tela(", h_limpar_tela},
};

static ExecResult st_return(Interpreter *I, const char *s) {
    const char *x = s + 8;
    while (g_ascii_isspace(*x)) x++;
    Value *v = *x ? eval(I, x) : val_null();
    if (I->error) {
        val_free(v);
        return flow_err();
    }
    return (ExecResult){FLOW_RETURN, v};
}

static ExecResult st_set(Interpreter *I, const char *s) {
    gboolean local = g_str_has_prefix(s, "setl ");
    const char *c = s + (local ? 5 : 4);
    while (g_ascii_isspace(*c)) c++;
    const char *b = c;
    while (word_char(*c)) c++;
    if (c == b || g_ascii_isdigit(*b)) {
        solua_error(I, "nome de variável inválido.");
        return flow_err();
    }
    char *name = g_strndup(b, c - b);
    while (g_ascii_isspace(*c)) c++;
    if (*c == ',') c++;
    Value *v = eval(I, c);
    if (I->error) {
        val_free(v);
        g_free(name);
        return flow_err();
    }
    set_var(I, name, v, local);
    g_free(name);
    return flow_ok();
}

static ExecResult st_window(Interpreter *I, GPtrArray *lines, int *ip) {
    const char *s = LINE_AT(lines, *ip)->text;
    const char *e = strstr(s, ") entao");
    int from = *ip + 1, end;
    if (!e) { solua_error(I, "uso: janela(titulo, largura, altura) entao"); return flow_err(); }
    if (!scan_block(lines, from, &end, NULL)) { solua_error(I, "bloco 'janela' sem 'fim'."); return flow_err(); }
    *ip = end;
    char *args = g_strndup(s + 7, e - (s + 7));
    gboolean ok = create_window(I, args);
    g_free(args);
    if (!ok) return flow_err();
    ExecResult r = execute_range(I, lines, from, end);
    if (I->window) gtk_widget_show_all(I->window);
    return r;
}

static gboolean run_body(Interpreter *I, GPtrArray *lines, int from, int to, ExecResult *result) {
    ExecResult r = execute_range(I, lines, from, to);
    if (r.flow == FLOW_OK) return FALSE;
    if (r.flow != FLOW_BREAK) *result = r;
    return TRUE;
}

static ExecResult st_if(Interpreter *I, GPtrArray *lines, int *ip) {
    const char *s = LINE_AT(lines, *ip)->text;
    int begin = *ip, end;
    GArray *marks = g_array_new(FALSE, FALSE, sizeof(int));
    if (!scan_block(lines, begin + 1, &end, marks)) {
        g_array_free(marks, TRUE);
        solua_error(I, "bloco 'se' sem 'fim'.");
        return flow_err();
    }
    *ip = end;
    char *cond = cut_entao(s + 3);
    Value *v = eval(I, cond);
    gboolean taken = truthy(v);
    val_free(v);
    g_free(cond);
    ExecResult r = flow_ok();
    int seg_from = begin + 1;
    for (guint k = 0;; k++) {
        int seg_to = k < marks->len ? g_array_index(marks, int, k) : end;
        if (I->error) { r = flow_err(); break; }
        if (taken) { r = execute_range(I, lines, seg_from, seg_to); break; }
        if (k >= marks->len) break;
        int m = g_array_index(marks, int, k);
        Line *ml = LINE_AT(lines, m);
        seg_from = m + 1;
        if (!strcmp(ml->text, "senao")) taken = TRUE;
        else {
            I->line = ml;
            cond = cut_entao(ml->text + 9);
            v = eval(I, cond);
            taken = truthy(v);
            val_free(v);
            g_free(cond);
        }
    }
    g_array_free(marks, TRUE);
    return r;
}

static ExecResult st_while(Interpreter *I, GPtrArray *lines, int *ip) {
    const char *s = LINE_AT(lines, *ip)->text;
    int from = *ip + 1, end;
    if (!scan_block(lines, from, &end, NULL)) { solua_error(I, "bloco 'enquanto' sem 'fim'."); return flow_err(); }
    *ip = end;
    char *cond = cut_entao(s + 9);
    ExecResult result = flow_ok();
    while (TRUE) {
        Value *v = eval(I, cond);
        gboolean go = truthy(v);
        val_free(v);
        if (I->error) { result = flow_err(); break; }
        if (!go) break;
        if (run_body(I, lines, from, end, &result)) break;
    }
    g_free(cond);
    return result;
}

static ExecResult st_for(Interpreter *I, GPtrArray *lines, int *ip) {
    const char *s = LINE_AT(lines, *ip)->text;
    int from = *ip + 1, end;
    if (!scan_block(lines, from, &end, NULL)) { solua_error(I, "bloco 'para' sem 'fim'."); return flow_err(); }
    *ip = end;
    char *head = cut_entao(s + 5);
    ExecResult result = flow_ok();
    char *in = strstr(head, " em ");

    if (in) {
        *in = 0;
        char *var = g_strstrip(head);
        Value *coll = eval(I, in + 4);
        if (I->error) result = flow_err();
        else if (coll->type == V_LIST) {
            for (guint i = 0; i < coll->list->len; i++) {
                set_var(I, var, val_copy(g_ptr_array_index(coll->list, i)), TRUE);
                if (run_body(I, lines, from, end, &result)) break;
            }
        } else if (coll->type == V_DICT) {
            GPtrArray *keys = sorted_keys(coll);
            for (guint i = 0; i < keys->len; i++) {
                set_var(I, var, val_str(g_ptr_array_index(keys, i)), TRUE);
                if (run_body(I, lines, from, end, &result)) break;
            }
            g_ptr_array_free(keys, TRUE);
        } else if (coll->type == V_STR) {
            for (const char *p = coll->str; *p; p = g_utf8_next_char(p)) {
                char *ch = g_strndup(p, g_utf8_next_char(p) - p);
                set_var(I, var, val_str(ch), TRUE);
                g_free(ch);
                if (run_body(I, lines, from, end, &result)) break;
            }
        } else {
            solua_error(I, "este valor não pode ser percorrido com 'para ... em'.");
            result = flow_err();
        }
        val_free(coll);
    } else {
        char *sep = strstr(head, " de ");
        if (!sep) {
            solua_error(I, "uso: para x de a até b entao  |  para x em colecao entao");
            g_free(head);
            return flow_err();
        }
        *sep = 0;
        char *var = g_strstrip(head);
        char *range = sep + 4;
        char *to_sep = strstr(range, " até ");
        size_t tl = strlen(" até ");
        if (!to_sep) {
            to_sep = strstr(range, " ate ");
            tl = strlen(" ate ");
        }
        if (!to_sep) {
            solua_error(I, "uso: para x de a até b entao");
            g_free(head);
            return flow_err();
        }
        *to_sep = 0;
        char *stop = to_sep + tl;
        char *step_sep = strstr(stop, " passo ");
        long st = 1;
        if (step_sep) {
            *step_sep = 0;
            Value *sv = eval(I, step_sep + 7);
            st = (long)fabs(number(sv));
            val_free(sv);
            if (st < 1) solua_error(I, "passo inválido.");
        }
        Value *sa = eval(I, range), *sb = eval(I, stop);
        long a = (long)number(sa), b = (long)number(sb);
        val_free(sa);
        val_free(sb);
        if (I->error) result = flow_err();
        else {
            gboolean up = a <= b;
            for (long z = a; up ? z <= b : z >= b; z += up ? st : -st) {
                set_var(I, var, val_num((double)z), TRUE);
                if (run_body(I, lines, from, end, &result)) break;
            }
        }
    }
    g_free(head);
    return result;
}

static ExecResult execute_line(Interpreter *I, GPtrArray *lines, int *ip) {
    Line *ln = LINE_AT(lines, *ip);
    const char *s = ln->text;
    I->line = ln;

    if (keyword(s, "comentario")) return flow_ok();
    if (!strcmp(s, "pare") || !strcmp(s, "quebrar")) return (ExecResult){FLOW_BREAK, NULL};
    if (keyword(s, "retornar")) return st_return(I, s);
    if (!strcmp(s, "limpar") || !strcmp(s, "limpar()")) { clear_screen(); return flow_ok(); }
    if (g_str_has_prefix(s, "set ") || g_str_has_prefix(s, "setl ")) return st_set(I, s);
    if (g_str_has_prefix(s, "janela(")) return st_window(I, lines, ip);
    if (g_str_has_prefix(s, "funcao ")) {
        int end;
        if (!scan_block(lines, *ip + 1, &end, NULL)) { solua_error(I, "função sem 'fim'."); return flow_err(); }
        *ip = end;
        return flow_ok();
    }
    if (g_str_has_prefix(s, "se ")) return st_if(I, lines, ip);
    if (g_str_has_prefix(s, "enquanto ")) return st_while(I, lines, ip);
    if (g_str_has_prefix(s, "para ")) return st_for(I, lines, ip);
    if (!strcmp(s, "fim") || keyword(s, "senao")) {
        solua_error(I, "'%s' sem bloco correspondente.", s);
        return flow_err();
    }

    for (guint i = 0; i < G_N_ELEMENTS(statements); i++) {
        if (!g_str_has_prefix(s, statements[i].prefix)) continue;
        char *inner = inner_args(s, strlen(statements[i].prefix));
        GPtrArray *args = split_args(inner);
        statements[i].fn(I, args);
        g_ptr_array_free(args, TRUE);
        g_free(inner);
        return I->error ? flow_err() : flow_ok();
    }

    Value *v = eval(I, s);
    val_free(v);
    return I->error ? flow_err() : flow_ok();
}

static ExecResult execute_range(Interpreter *I, GPtrArray *lines, int from, int to) {
    for (int i = from; i < to; i++) {
        ExecResult r = execute_line(I, lines, &i);
        if (r.flow != FLOW_OK) return r;
        if (I->error) return flow_err();
    }
    return flow_ok();
}

int main(int argc, char **argv) {
    if (argc != 2) {
        fprintf(stderr, "Uso: %s arquivo.soll\n", argv[0]);
        return 1;
    }
    if (!g_str_has_suffix(argv[1], ".soll")) {
        fprintf(stderr, "Erro: o arquivo precisa terminar em .soll\n");
        return 1;
    }
    srand((unsigned)time(NULL));

    Interpreter I = {0};
    I.globals = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, (GDestroyNotify)val_free);
    I.functions = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, function_free);
    I.ui = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, (GDestroyNotify)g_object_unref);
    I.imported = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, NULL);
    I.sources = g_ptr_array_new_with_free_func((GDestroyNotify)g_ptr_array_unref);
    I.scope = scope_new(NULL);

    GPtrArray *lines = load_lines(argv[1]);
    if (!lines) {
        fprintf(stderr, "Erro ao abrir %s\n", argv[1]);
        return 1;
    }
    g_ptr_array_add(I.sources, lines);
    g_hash_table_add(I.imported, g_canonicalize_filename(argv[1], NULL));

    define_functions(&I, lines);
    if (!I.error) {
        ExecResult r = execute_range(&I, lines, 0, lines->len);
        val_free(r.value);
    }

    if (!I.error && I.gtk_started) gtk_main();

    int code = I.error ? 1 : 0;
    scope_free(I.scope);
    g_hash_table_destroy(I.ui);
    g_hash_table_destroy(I.functions);
    g_hash_table_destroy(I.globals);
    g_hash_table_destroy(I.imported);
    g_ptr_array_free(I.sources, TRUE);
    return code;
}