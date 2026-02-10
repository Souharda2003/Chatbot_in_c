/* chat_bot.c -(math + search/video/photo/info links + learning + copy button)
   Build: gcc -std=c99 -Wall -lm -o chat_bot.c
   Run:   ./chat_bot patterns.txt
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <time.h>
#include <math.h>
#include <errno.h>

#define LINE_BUF 4096
#define INIT_PATTERNS 32
#define INIT_RESPONSES 2

typedef struct {
    char *pattern;
    char **responses;
    int resp_count;
    int resp_cap;
} Pattern;

typedef struct {
    Pattern *arr;
    int count;
    int cap;
} PatternList;

/* --- utilities --- */
static char *xstrdup(const char *s) {
    char *d = malloc(strlen(s) + 1);
    if (!d) { perror("malloc"); exit(1); }
    strcpy(d, s);
    return d;
}
static char *trim_inplace(char *s) {
    if (!s) return s;
    while (isspace((unsigned char)*s)) s++;
    if (*s == 0) return s;
    char *end = s + strlen(s) - 1;
    while (end > s && isspace((unsigned char)*end)) end--;
    *(end + 1) = '\0';
    return s;
}
static char *to_lower_dup(const char *s) {
    char *d = xstrdup(s);
    for (char *p = d; *p; ++p) *p = (char)tolower((unsigned char)*p);
    return d;
}

/* --- pattern list management --- */
static void init_pattern_list(PatternList *pl) {
    pl->cap = INIT_PATTERNS;
    pl->count = 0;
    pl->arr = malloc(sizeof(Pattern) * pl->cap);
    if (!pl->arr) { perror("malloc"); exit(1); }
    for (int i = 0; i < pl->cap; ++i) {
        pl->arr[i].pattern = NULL;
        pl->arr[i].responses = NULL;
        pl->arr[i].resp_count = 0;
        pl->arr[i].resp_cap = 0;
    }
}
static void free_pattern_list(PatternList *pl) {
    for (int i = 0; i < pl->count; ++i) {
        free(pl->arr[i].pattern);
        for (int j = 0; j < pl->arr[i].resp_count; ++j)
            free(pl->arr[i].responses[j]);
        free(pl->arr[i].responses);
    }
    free(pl->arr);
    pl->arr = NULL;
    pl->count = pl->cap = 0;
}
static void ensure_pattern_capacity(PatternList *pl) {
    if (pl->count >= pl->cap) {
        pl->cap *= 2;
        pl->arr = realloc(pl->arr, sizeof(Pattern) * pl->cap);
        if (!pl->arr) { perror("realloc"); exit(1); }
        for (int i = pl->count; i < pl->cap; ++i) {
            pl->arr[i].pattern = NULL;
            pl->arr[i].responses = NULL;
            pl->arr[i].resp_count = 0;
            pl->arr[i].resp_cap = 0;
        }
    }
}
static void add_response_to_pattern(Pattern *p, const char *response) {
    if (p->resp_count >= p->resp_cap) {
        int newcap = p->resp_cap == 0 ? INIT_RESPONSES : p->resp_cap * 2;
        p->responses = realloc(p->responses, sizeof(char *) * newcap);
        if (!p->responses) { perror("realloc"); exit(1); }
        p->resp_cap = newcap;
    }
    p->responses[p->resp_count++] = xstrdup(response);
}
static Pattern *find_pattern(PatternList *pl, const char *pattern_lower) {
    for (int i = 0; i < pl->count; ++i)
        if (strcmp(pl->arr[i].pattern, pattern_lower) == 0)
            return &pl->arr[i];
    return NULL;
}
static void add_pattern_line(PatternList *pl, const char *pattern_raw, const char *response_raw) {
    char *plow = to_lower_dup(pattern_raw);
    Pattern *p = find_pattern(pl, plow);
    if (!p) {
        ensure_pattern_capacity(pl);
        p = &pl->arr[pl->count++];
        p->pattern = plow;
        p->responses = NULL;
        p->resp_count = 0;
        p->resp_cap = 0;
    } else {
        free(plow);
    }
    add_response_to_pattern(p, response_raw);
}
static int load_patterns_from_file(const char *fname, PatternList *pl) {
    FILE *f = fopen(fname, "r");
    if (!f) return 0;
    init_pattern_list(pl);
    char buf[LINE_BUF];
    int loaded = 0;
    while (fgets(buf, sizeof(buf), f)) {
        char *line = buf;
        char *nl = strchr(line, '\n'); if (nl) *nl = '\0';
        trim_inplace(line);
        if (line[0] == '#' || line[0] == '\0') continue;
        char *sep = strchr(line, '|');
        if (!sep) continue;
        *sep = '\0';
        char *pattern = trim_inplace(line);
        char *response = trim_inplace(sep + 1);
        add_pattern_line(pl, pattern, response);
        loaded++;
    }
    fclose(f);
    return loaded;
}
static int append_line_to_file(const char *fname, const char *line) {
    FILE *f = fopen(fname, "a");
    if (!f) return 0;
    fprintf(f, "%s\n", line);
    fclose(f);
    return 1;
}
static int pattern_matches_input(const char *input, Pattern *p) {
    char *in = to_lower_dup(input);
    int matched = strstr(in, p->pattern) != NULL;
    free(in);
    return matched;
}
static const char *choose_response(Pattern *p) {
    if (p->resp_count == 0) return NULL;
    return p->responses[rand() % p->resp_count];
}

/*  Math evaluator */
static const char *expr_ptr;
static void skip_spaces_parser(void) { while (*expr_ptr && isspace((unsigned char)*expr_ptr)) expr_ptr++; }
static double parse_number(void) {
    skip_spaces_parser();
    char *endptr = NULL;
    double val = strtod(expr_ptr, &endptr);
    if (endptr == expr_ptr) return NAN;
    expr_ptr = endptr;
    return val;
}
static double parse_factor(void);
static double parse_power(void) {
    double left = parse_factor();
    skip_spaces_parser();
    while (*expr_ptr == '^') {
        expr_ptr++;
        double right = parse_power();
        left = pow(left, right);
        skip_spaces_parser();
    }
    return left;
}
static double parse_term(void) {
    double val = parse_power();
    skip_spaces_parser();
    while (*expr_ptr == '*' || *expr_ptr == '/') {
        char op = *expr_ptr; expr_ptr++;
        double rhs = parse_power();
        if (op == '*') val *= rhs; else val /= rhs;
        skip_spaces_parser();
    }
    return val;
}
static double parse_expr_impl(void) {
    double val = parse_term();
    skip_spaces_parser();
    while (*expr_ptr == '+' || *expr_ptr == '-') {
        char op = *expr_ptr; expr_ptr++;
        double rhs = parse_term();
        if (op == '+') val += rhs; else val -= rhs;
        skip_spaces_parser();
    }
    return val;
}
static double parse_factor(void) {
    skip_spaces_parser();
    if (*expr_ptr == '+' || *expr_ptr == '-') {
        int sign = (*expr_ptr == '-') ? -1 : 1; expr_ptr++;
        return sign * parse_factor();
    }
    if (*expr_ptr == '(') {
        expr_ptr++;
        double v = parse_expr_impl();
        skip_spaces_parser();
        if (*expr_ptr == ')') expr_ptr++;
        return v;
    }
    double n = parse_number();
    return n;
}
static int evaluate_math_expr(const char *s, double *out) {
    expr_ptr = s;
    skip_spaces_parser();
    int seen_valid = 0;
    for (const char *p = s; *p; ++p) {
        unsigned char c = (unsigned char)*p;
        if (isdigit(c) || isspace(c) || c=='.' || c=='+' || c=='-' || c=='*' || c=='/' || c=='^' || c=='(' || c==')') { seen_valid = 1; continue; }
        else return 0;
    }
    if (!seen_valid) return 0;
    errno = 0;
    double v = parse_expr_impl();
    skip_spaces_parser();
    if (*expr_ptr != '\0') return 0;
    if (isnan(v) || isinf(v)) return 0;
    *out = v;
    return 1;
}
static int is_math_like(const char *s) {
    int has_digit = 0, has_op = 0;
    for (const char *p = s; *p; ++p) {
        if (isdigit((unsigned char)*p)) has_digit = 1;
        if (*p=='+'||*p=='-'||*p=='*'||*p=='/'||*p=='^') has_op = 1;
    }
    if (!has_digit) return 0;
    if (has_op) return 1;
    for (const char *p = s; *p; ++p)
        if (*p=='('||*p==')') return 1;
    return 0;
}

/* URL encode + link helpers*/
static char *url_encode(const char *s) {
    size_t len = strlen(s);
    char *out = malloc(len * 3 + 1);
    if (!out) return NULL;
    char *d = out;
    for (; *s; ++s) {
        unsigned char c = (unsigned char)*s;
        if (isalnum(c) || c=='-'|| c=='_' || c=='.' || c=='~') { *d++ = c; }
        else if (c == ' ') { *d++ = '+'; }
        else { sprintf(d, "%%%02X", c); d += 3; }
    }
    *d = '\0';
    return out;
}
static int contains_word_lower(const char *hay, const char *word) {
    char *h = to_lower_dup(hay);
    char *w = to_lower_dup(word);
    int found = strstr(h, w) != NULL;
    free(h); free(w);
    return found;
}

/* --- COPY FUNCTION --- */
static void copy_to_clipboard(const char *text) {
    if (!text) return;

#ifdef _WIN32
    char cmd[5000];
    snprintf(cmd, sizeof(cmd), "echo %s | clip", text);
    system(cmd);
#elif __APPLE__
    char cmd[5000];
    snprintf(cmd, sizeof(cmd), "echo \"%s\" | pbcopy", text);
    system(cmd);
#else
    char cmd[5000];
    snprintf(cmd, sizeof(cmd), "echo \"%s\" | xclip -selection clipboard", text);
    system(cmd);
#endif
    printf("Copied to clipboard!\n");
}

/* --- SEARCH LINK WITH COPY BUTTON --- */
static void respond_with_search_link(const char *user_query) {
    char *enc = url_encode(user_query);
    if (!enc) enc = xstrdup("");
    char link[4096];
    snprintf(link, sizeof(link),
             "https://www.google.com/search?q=%s", enc);

    printf("C-Bot: I searched online for you:\n%s\n", link);

    printf("Press 'c' to copy this link to clipboard: ");
    int ch = getchar();
    if (ch == 'c' || ch == 'C') {
        copy_to_clipboard(link);
    }
    if (ch != '\n') getchar();

    free(enc);
}

/* --- MEDIA LINK WITH COPY BUTTON --- */
static void respond_with_media_link(const char *user) {
    char qbuf[2048];
    strncpy(qbuf, user, sizeof(qbuf)-1);
    qbuf[sizeof(qbuf)-1] = '\0';

    const char *tokens[] = { "video", "youtube", "photo", "image", "picture", "pic", "info", "information", "details", "wiki", "site", "link", "show", "give", "me", "please", "pls", NULL };
    
    char clean[2048]; clean[0]='\0';
    char *tok;
    char *saveptr;
    char copy[2048];
    strncpy(copy, qbuf, sizeof(copy)-1); copy[sizeof(copy)-1]=0;
    for (tok = strtok_r(copy, " ", &saveptr); tok; tok = strtok_r(NULL, " ", &saveptr)) {
        int skip = 0;
        for (int i=0; tokens[i]; ++i) {
            if (strcasecmp(tok, tokens[i])==0) { skip = 1; break; }
        }
        if (!skip) {
            if (clean[0]) strncat(clean, " ", sizeof(clean)-strlen(clean)-1);
            strncat(clean, tok, sizeof(clean)-strlen(clean)-1);
        }
    }
    char *query = clean;
    trim_inplace(query);
    if (query[0] == '\0') query = (char *)user;

    char *enc = url_encode(query ? query : "");
    if (!enc) enc = xstrdup("");

    char link[4096];

    if (contains_word_lower(user, "video") || contains_word_lower(user, "youtube")) {
        snprintf(link, sizeof(link), "https://www.youtube.com/results?search_query=%s", enc);
        printf("C-Bot: YouTube link:\n%s\n", link);

    } else if (contains_word_lower(user, "photo") || contains_word_lower(user, "image") ||
               contains_word_lower(user, "picture") || contains_word_lower(user, "pic")) {
        snprintf(link, sizeof(link), "https://www.google.com/search?tbm=isch&q=%s", enc);
        printf("C-Bot: Image search link:\n%s\n", link);

    } else if (contains_word_lower(user, "wiki")) {
        snprintf(link, sizeof(link), "https://en.wikipedia.org/w/index.php?search=%s", enc);
        printf("C-Bot: Wikipedia:\n%s\n", link);

    } else {
        respond_with_search_link(user);
        free(enc);
        return;
    }

    printf("Press 'c' to copy this link to clipboard: ");
    int ch = getchar();
    if (ch == 'c' || ch == 'C') {
        copy_to_clipboard(link);
    }
    if (ch != '\n') getchar();

    free(enc);
}

/* MAIN LOOP*/
int main(int argc, char **argv) {
    const char *pattern_file = (argc > 1) ? argv[1] : "patterns.txt";
    srand((unsigned int)time(NULL));

    PatternList pl;
    int loaded = load_patterns_from_file(pattern_file, &pl);
    printf("C-Bot loaded %d patterns.\n", loaded);
    printf("Type something! (/exit to quit)\n\n");

    char user[2048], teach[2048];
    while (1) {
        printf("You: ");
        if (!fgets(user, sizeof(user), stdin)) break;
        char *nl = strchr(user, '\n'); if (nl) *nl = '\0';
        trim_inplace(user);
        if (strcmp(user, "/exit") == 0) break;
        if (user[0] == '\0') continue;

        /* priority: media/info requests */
        if (contains_word_lower(user, "video") || contains_word_lower(user, "youtube") ||
            contains_word_lower(user, "photo") || contains_word_lower(user, "image") ||
            contains_word_lower(user, "picture") || contains_word_lower(user, "pic") ||
            contains_word_lower(user, "info") || contains_word_lower(user, "information") ||
            contains_word_lower(user, "details") || contains_word_lower(user, "wiki") ) {
            respond_with_media_link(user);
            continue;
        }

        /* math handling */
        if (is_math_like(user)) {
            double val;
            if (evaluate_math_expr(user, &val)) {
                double iv = round(val);
                if (fabs(val - iv) < 1e-9) printf("C-Bot: %.0f\n", iv);
                else printf("C-Bot: %g\n", val);
                continue;
            }
        }

        /* pattern matching fallback */
        int matched = -1;
        for (int i = 0; i < pl.count; ++i) {
            if (pattern_matches_input(user, &pl.arr[i])) { matched = i; break; }
        }

        if (matched >= 0) {
            printf("C-Bot: %s\n", choose_response(&pl.arr[matched]));
        } else {
            /* new feature: online search fallback */
            respond_with_search_link(user);

            /* optional self-learning */
            printf("C-Bot: Want to teach me a direct answer for next time? (y/n): ");
            char resp[4];
            if (fgets(resp, sizeof(resp), stdin)) {
                if (resp[0]=='y' || resp[0]=='Y') {
                    printf("You (answer): ");
                    if (fgets(teach, sizeof(teach), stdin)) {
                        nl = strchr(teach, '\n'); if (nl) *nl = '\0';
                        trim_inplace(teach);
                        if (teach[0] != '\0') {
                            char linebuf[4096];
                            snprintf(linebuf, sizeof(linebuf), "%s|%s", user, teach);
                            if (append_line_to_file(pattern_file, linebuf)) {
                                printf("C-Bot: Learned! Saved to %s\n", pattern_file);
                                free_pattern_list(&pl);
                                load_patterns_from_file(pattern_file, &pl);
                            } else {
                                printf("C-Bot: Failed to save learning.\n");
                            }
                        }
                    }
                }
            }
        }
    }

    printf("C-Bot: Goodbye!\n");
    free_pattern_list(&pl);
    return 0;
}
