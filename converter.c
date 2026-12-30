#include "converter.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>
#include <errno.h>

/* ---------- small helpers ---------- */
static int ci_equal(const char *a, const char *b) {
    while (*a && *b) {
        if (toupper((unsigned char)*a) != toupper((unsigned char)*b)) return 0;
        a++; b++;
    }
    return *a == '\0' && *b == '\0';
}

const char *status_msg(Status s) {
    switch (s) {
        case OK:                   return "OK";
        case ERR_PARSE:            return "Invalid input. Format: <value> <from> to <to>  e.g. 100 cm to m";
        case ERR_UNKNOWN_UNIT:     return "Unknown unit";
        case ERR_CATEGORY_MISMATCH:return "Cannot convert between different categories";
        case ERR_INVALID_VALUE:    return "Value is not a valid finite number";
        case ERR_BELOW_ABS_ZERO:   return "Temperature below absolute zero";
        case ERR_UNKNOWN_CURRENCY: return "Unknown currency";
        case ERR_NEGATIVE_AMOUNT:  return "Amount cannot be negative";
        case ERR_OVERFLOW:         return "Result is too large";
    }
    return "Unknown error";
}

/* ---------- unit table ---------- */
typedef struct { const char *category; const char *name; double factor; } Unit; /* factor -> base unit */

static const Unit UNITS[] = {
    /* length (m) */
    {"length","mm",0.001},{"length","cm",0.01},{"length","m",1.0},{"length","km",1000.0},
    {"length","in",0.0254},{"length","ft",0.3048},{"length","yd",0.9144},{"length","mi",1609.344},
    /* mass (kg) */
    {"mass","mg",1e-6},{"mass","g",0.001},{"mass","kg",1.0},{"mass","t",1000.0},
    {"mass","oz",0.028349523125},{"mass","lb",0.45359237},
    /* volume (l) */
    {"volume","ml",0.001},{"volume","l",1.0},{"volume","m3",1000.0},{"volume","tsp",0.00492892159375},
    {"volume","tbsp",0.01478676478125},{"volume","cup",0.2365882365},{"volume","gal",3.785411784},
    /* time (s) */
    {"time","ms",0.001},{"time","s",1.0},{"time","min",60.0},{"time","h",3600.0},
    {"time","day",86400.0},{"time","week",604800.0},
    /* speed (m/s) */
    {"speed","m/s",1.0},{"speed","km/h",1000.0/3600.0},{"speed","mph",0.44704},{"speed","knot",1852.0/3600.0},
    /* area (m2) */
    {"area","cm2",0.0001},{"area","m2",1.0},{"area","km2",1e6},{"area","ha",10000.0},
    {"area","ft2",0.09290304},{"area","acre",4046.8564224},
    /* data (bytes) */
    {"data","bit",0.125},{"data","B",1.0},{"data","KB",1024.0},{"data","MB",1048576.0},
    {"data","GB",1073741824.0},{"data","TB",1099511627776.0},
    /* temperature (special formulas; factor unused) */
    {"temperature","C",0},{"temperature","F",0},{"temperature","K",0}
};
#define N_UNITS (sizeof(UNITS)/sizeof(UNITS[0]))

static const Unit *find_unit(const char *name) {
    for (size_t i = 0; i < N_UNITS; i++)
        if (strcmp(UNITS[i].name, name) == 0) return &UNITS[i];   /* case-sensitive: B vs b, MB vs mb */
    return NULL;
}

static double temp_to_c(double v, char u) { return u=='C' ? v : u=='F' ? (v-32.0)*5.0/9.0 : v-273.15; }
static double c_to_temp(double c, char u) { return u=='C' ? c : u=='F' ? c*9.0/5.0+32.0 : c+273.15; }

Status convert_unit(double value, const char *from, const char *to, double *out) {
    if (!from || !to || !out) return ERR_PARSE;
    if (!isfinite(value)) return ERR_INVALID_VALUE;
    const Unit *f = find_unit(from), *t = find_unit(to);
    if (!f || !t) return ERR_UNKNOWN_UNIT;
    if (strcmp(f->category, t->category) != 0) return ERR_CATEGORY_MISMATCH;

    double r;
    if (strcmp(f->category, "temperature") == 0) {
        double c = temp_to_c(value, f->name[0]);
        if (c < -273.15) return ERR_BELOW_ABS_ZERO;
        r = c_to_temp(c, t->name[0]);
    } else {
        r = value * f->factor / t->factor;
    }
    if (!isfinite(r)) return ERR_OVERFLOW;
    *out = r;
    return OK;
}

void list_units(void) {
    const char *last = "";
    for (size_t i = 0; i < N_UNITS; i++) {
        if (strcmp(last, UNITS[i].category) != 0) {
            printf("%s  %-12s:", i ? "\n" : "", UNITS[i].category);
            last = UNITS[i].category;
        }
        printf(" %s", UNITS[i].name);
    }
    printf("\n");
}

/* ---------- currency ---------- */
#define MAX_RATES 64
typedef struct { char code[8]; double rate; } Rate;
static Rate rates[MAX_RATES] = {
    {"USD",1.0},{"INR",83.0},{"EUR",0.92},{"GBP",0.79},{"JPY",150.0},
    {"AUD",1.52},{"CAD",1.36},{"CHF",0.88},{"CNY",7.2},{"AED",3.6725}
};
static int n_rates = 10;

static const Rate *find_rate(const char *code) {
    for (int i = 0; i < n_rates; i++)
        if (ci_equal(rates[i].code, code)) return &rates[i];
    return NULL;
}

Status convert_currency(double amount, const char *from, const char *to, double *out) {
    if (!from || !to || !out) return ERR_PARSE;
    if (!isfinite(amount)) return ERR_INVALID_VALUE;
    if (amount < 0) return ERR_NEGATIVE_AMOUNT;
    const Rate *f = find_rate(from), *t = find_rate(to);
    if (!f || !t) return ERR_UNKNOWN_CURRENCY;
    double r = amount / f->rate * t->rate;
    if (!isfinite(r)) return ERR_OVERFLOW;
    *out = r;
    return OK;
}

/* File format: one "CODE RATE" per line, '#' = comment. */
int load_rates_file(const char *path) {
    FILE *fp = fopen(path, "r");
    if (!fp) return -1;
    char line[128]; int loaded = 0;
    while (fgets(line, sizeof line, fp)) {
        char code[8]; double rate;
        if (line[0] == '#') continue;
        if (sscanf(line, "%7s %lf", code, &rate) != 2) continue;
        if (!isfinite(rate) || rate <= 0) continue;
        for (char *p = code; *p; p++) *p = (char)toupper((unsigned char)*p);
        Rate *slot = (Rate *)find_rate(code);
        if (!slot) {
            if (n_rates >= MAX_RATES) continue;
            slot = &rates[n_rates++];
            strcpy(slot->code, code);
        }
        slot->rate = rate;
        loaded++;
    }
    fclose(fp);
    return loaded;
}

void list_currencies(void) {
    printf("  currency    :");
    for (int i = 0; i < n_rates; i++) printf(" %s", rates[i].code);
    printf("\n");
}

/* ---------- parsing & formatting ---------- */
/* Splits `line` into whitespace-separated tokens (max 4, each < NAME_LEN*2). */
Status parse_request(const char *line, double *value, char *from, char *to) {
    char tok[4][32];
    int n = 0;
    const char *p = line;
    while (*p) {
        while (isspace((unsigned char)*p)) p++;
        if (!*p) break;
        if (n == 4) return ERR_PARSE;                 /* too many tokens */
        size_t len = 0;
        while (*p && !isspace((unsigned char)*p)) {
            if (len >= sizeof tok[0] - 1) return ERR_PARSE;  /* token too long */
            tok[n][len++] = *p++;
        }
        tok[n][len] = '\0';
        n++;
    }
    if (n != 4 || !ci_equal(tok[2], "to")) return ERR_PARSE;

    /* only plain decimal numbers (reject hex, nan, inf) */
    if (strspn(tok[0], "0123456789+-.eE") != strlen(tok[0])) return ERR_PARSE;
    char *end; errno = 0;
    double v = strtod(tok[0], &end);
    if (end == tok[0] || *end != '\0') return ERR_PARSE;
    if (errno == ERANGE && !isfinite(v)) return ERR_OVERFLOW;

    if (strlen(tok[1]) >= NAME_LEN || strlen(tok[3]) >= NAME_LEN) return ERR_PARSE;
    *value = v;
    strcpy(from, tok[1]);
    strcpy(to, tok[3]);
    return OK;
}

/* Rounds half away from zero, prints with up to `places` decimals, strips trailing zeros. */
void format_number(double x, int places, char *buf, size_t n) {
    if (!isfinite(x)) { snprintf(buf, n, "%s", "invalid"); return; }
    if (fabs(x) >= 1e15) { snprintf(buf, n, "%.6e", x); return; }
    double scale = pow(10.0, places);
    double r = round(x * scale) / scale;
    snprintf(buf, n, "%.*f", places, r);
    if (strchr(buf, '.')) {
        size_t l = strlen(buf);
        while (l > 0 && buf[l-1] == '0') buf[--l] = '\0';
        if (l > 0 && buf[l-1] == '.') buf[--l] = '\0';
    }
    if (strcmp(buf, "-0") == 0) strcpy(buf, "0");
}
