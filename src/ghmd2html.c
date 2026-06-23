#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include <ctype.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/*
 * ghmd2html C core
 * -----------------
 * This file implements a compact, allocation-conscious GitHub-flavoured
 * Markdown renderer.  It intentionally has no dependencies beyond R's C API
 * and the C standard library, so it builds with ordinary R toolchains on
 * Linux, Windows/Rtools, and macOS.
 *
 * The renderer follows the behaviour used by the JavaScript editor bundled in
 * inst/reference/index.html in spirit: first parse GitHub-flavoured Markdown,
 * then directly emit the GitHub-specific post-processing that the editor does
 * in JavaScript: alerts, math fences, heading slugs, colour chips, and diagram
 * fence containers.  The implementation is deliberately pragmatic rather than
 * a byte-for-byte clone of GitHub's production renderer.
 */

typedef struct {
  char *data;
  size_t len;
  size_t cap;
} StrBuf;

typedef struct {
  char *s;
  size_t len;
} Line;

typedef struct {
  Line *v;
  int n;
  char *storage;
} Lines;

typedef struct {
  char **slugs;
  int *counts;
  int n;
  int cap;
} SlugMap;

typedef struct {
  SlugMap headings;
} RenderCtx;

typedef struct {
  char **v;
  size_t *len;
  int n;
} Cells;

static void *xmalloc(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) Rf_error("ghmd2html: memory allocation failed");
  return p;
}

static void *xrealloc(void *p, size_t n) {
  void *q = realloc(p, n ? n : 1);
  if (!q) Rf_error("ghmd2html: memory allocation failed");
  return q;
}

static char *xstrndup_local(const char *s, size_t n) {
  char *out = (char *)xmalloc(n + 1);
  if (n) memcpy(out, s, n);
  out[n] = '\0';
  return out;
}

static char *xstrdup_local(const char *s) {
  return xstrndup_local(s, strlen(s));
}

static void sb_init(StrBuf *b) {
  b->cap = 4096;
  b->len = 0;
  b->data = (char *)xmalloc(b->cap);
  b->data[0] = '\0';
}

static void sb_free(StrBuf *b) {
  free(b->data);
  b->data = NULL;
  b->len = b->cap = 0;
}

static void sb_reserve(StrBuf *b, size_t extra) {
  size_t need = b->len + extra + 1;
  if (need <= b->cap) return;
  while (b->cap < need) b->cap *= 2;
  b->data = (char *)xrealloc(b->data, b->cap);
}

static void sb_appendn(StrBuf *b, const char *s, size_t n) {
  if (!n) return;
  sb_reserve(b, n);
  memcpy(b->data + b->len, s, n);
  b->len += n;
  b->data[b->len] = '\0';
}

static void sb_append(StrBuf *b, const char *s) {
  sb_appendn(b, s, strlen(s));
}

static void sb_putc(StrBuf *b, char c) {
  sb_reserve(b, 1);
  b->data[b->len++] = c;
  b->data[b->len] = '\0';
}

static void sb_appendf(StrBuf *b, const char *fmt, ...) {
  va_list ap;
  char stack[512];
  va_start(ap, fmt);
  int n = vsnprintf(stack, sizeof(stack), fmt, ap);
  va_end(ap);
  if (n < 0) return;
  if ((size_t)n < sizeof(stack)) {
    sb_appendn(b, stack, (size_t)n);
    return;
  }
  char *heap = (char *)xmalloc((size_t)n + 1);
  va_start(ap, fmt);
  vsnprintf(heap, (size_t)n + 1, fmt, ap);
  va_end(ap);
  sb_appendn(b, heap, (size_t)n);
  free(heap);
}

static const char *sb_cstr(StrBuf *b) {
  sb_reserve(b, 0);
  b->data[b->len] = '\0';
  return b->data;
}

static int ascii_tolower_int(int c) {
  return (c >= 'A' && c <= 'Z') ? c + ('a' - 'A') : c;
}

static int ascii_toupper_int(int c) {
  return (c >= 'a' && c <= 'z') ? c - ('a' - 'A') : c;
}

static int ascii_ncasecmp(const char *a, const char *b, size_t n) {
  for (size_t i = 0; i < n; ++i) {
    int ca = ascii_tolower_int((unsigned char)a[i]);
    int cb = ascii_tolower_int((unsigned char)b[i]);
    if (ca != cb) return ca - cb;
    if (ca == 0) return 0;
  }
  return 0;
}

static void append_html_escaped_char(StrBuf *out, char c) {
  switch (c) {
    case '&': sb_append(out, "&amp;"); break;
    case '<': sb_append(out, "&lt;"); break;
    case '>': sb_append(out, "&gt;"); break;
    case '"': sb_append(out, "&quot;"); break;
    case '\'': sb_append(out, "&#39;"); break;
    default: sb_putc(out, c); break;
  }
}

static void append_html_escaped(StrBuf *out, const char *s, size_t n) {
  for (size_t i = 0; i < n; ++i) append_html_escaped_char(out, s[i]);
}

static void append_attr_escaped(StrBuf *out, const char *s, size_t n) {
  append_html_escaped(out, s, n);
}

static size_t leading_spaces(const char *s) {
  size_t n = 0;
  while (s[n] == ' ') ++n;
  return n;
}

static int is_blank_text(const char *s) {
  while (*s) {
    if (*s != ' ' && *s != '\t') return 0;
    ++s;
  }
  return 1;
}

static int is_blank_line(Line line) {
  return is_blank_text(line.s);
}

static void trim_span(const char **p, size_t *n) {
  const char *s = *p;
  size_t len = *n;
  while (len && (s[0] == ' ' || s[0] == '\t' || s[0] == '\n' || s[0] == '\r')) {
    ++s;
    --len;
  }
  while (len && (s[len - 1] == ' ' || s[len - 1] == '\t' || s[len - 1] == '\n' || s[len - 1] == '\r')) --len;
  *p = s;
  *n = len;
}


static Lines split_lines(const char *text) {
  Lines out;
  out.v = NULL;
  out.n = 0;
  out.storage = NULL;

  size_t src_len = strlen(text);
  char *norm = (char *)xmalloc(src_len + 2);
  size_t j = 0;
  for (size_t i = 0; i < src_len; ++i) {
    if (text[i] == '\r') {
      if (i + 1 < src_len && text[i + 1] == '\n') continue;
      norm[j++] = '\n';
    } else {
      norm[j++] = text[i];
    }
  }
  norm[j] = '\0';

  int count = 1;
  for (size_t i = 0; i < j; ++i) if (norm[i] == '\n') ++count;
  out.v = (Line *)xmalloc(sizeof(Line) * (size_t)count);
  out.n = count;
  out.storage = norm;

  int idx = 0;
  char *start = norm;
  for (size_t i = 0; i <= j; ++i) {
    if (norm[i] == '\n' || norm[i] == '\0') {
      norm[i] = '\0';
      out.v[idx].s = start;
      out.v[idx].len = strlen(start);
      ++idx;
      start = norm + i + 1;
    }
  }
  return out;
}

static void free_lines(Lines *l) {
  free(l->v);
  free(l->storage);
  l->v = NULL;
  l->storage = NULL;
  l->n = 0;
}

static void slugmap_init(SlugMap *m) {
  m->slugs = NULL;
  m->counts = NULL;
  m->n = 0;
  m->cap = 0;
}

static void slugmap_free(SlugMap *m) {
  for (int i = 0; i < m->n; ++i) free(m->slugs[i]);
  free(m->slugs);
  free(m->counts);
  m->slugs = NULL;
  m->counts = NULL;
  m->n = m->cap = 0;
}

static char *unique_slug(RenderCtx *ctx, const char *text, size_t n) {
  StrBuf slug;
  sb_init(&slug);
  int prev_dash = 0;
  const char *p = text;
  size_t len = n;
  trim_span(&p, &len);

  for (size_t i = 0; i < len; ++i) {
    unsigned char c = (unsigned char)p[i];
    if ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c >= 128) {
      sb_putc(&slug, (char)ascii_tolower_int(c));
      prev_dash = 0;
    } else if (c == ' ' || c == '\t' || c == '_' || c == '-') {
      if (!prev_dash && slug.len) {
        sb_putc(&slug, '-');
        prev_dash = 1;
      }
    }
  }
  while (slug.len && slug.data[slug.len - 1] == '-') slug.data[--slug.len] = '\0';
  if (!slug.len) sb_append(&slug, "heading");

  int found = -1;
  for (int i = 0; i < ctx->headings.n; ++i) {
    if (strcmp(ctx->headings.slugs[i], slug.data) == 0) {
      found = i;
      break;
    }
  }

  char *result;
  if (found >= 0) {
    int count = ctx->headings.counts[found]++;
    StrBuf tmp;
    sb_init(&tmp);
    sb_appendf(&tmp, "%s-%d", slug.data, count);
    result = xstrdup_local(sb_cstr(&tmp));
    sb_free(&tmp);
  } else {
    if (ctx->headings.n == ctx->headings.cap) {
      ctx->headings.cap = ctx->headings.cap ? ctx->headings.cap * 2 : 16;
      ctx->headings.slugs = (char **)xrealloc(ctx->headings.slugs, sizeof(char *) * (size_t)ctx->headings.cap);
      ctx->headings.counts = (int *)xrealloc(ctx->headings.counts, sizeof(int) * (size_t)ctx->headings.cap);
    }
    ctx->headings.slugs[ctx->headings.n] = xstrdup_local(slug.data);
    ctx->headings.counts[ctx->headings.n] = 1;
    ctx->headings.n++;
    result = xstrdup_local(slug.data);
  }
  sb_free(&slug);
  return result;
}

static int parse_heading(Line line, int *level, const char **content, size_t *content_len) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  int n = 0;
  while (s[n] == '#') ++n;
  if (n < 1 || n > 6) return 0;
  if (s[n] && s[n] != ' ' && s[n] != '\t') return 0;
  const char *p = s + n;
  while (*p == ' ' || *p == '\t') ++p;
  size_t len = strlen(p);
  while (len && (p[len - 1] == ' ' || p[len - 1] == '\t')) --len;
  while (len && p[len - 1] == '#') {
    size_t k = len;
    while (k && p[k - 1] == '#') --k;
    if (k && (p[k - 1] == ' ' || p[k - 1] == '\t')) {
      len = k - 1;
      while (len && (p[len - 1] == ' ' || p[len - 1] == '\t')) --len;
    } else break;
  }
  *level = n;
  *content = p;
  *content_len = len;
  return 1;
}

static int is_hr(Line line) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  while (*s == ' ' || *s == '\t') ++s;
  char marker = *s;
  if (marker != '-' && marker != '*' && marker != '_') return 0;
  int count = 0;
  while (*s) {
    if (*s == marker) ++count;
    else if (*s != ' ' && *s != '\t') return 0;
    ++s;
  }
  return count >= 3;
}

static int parse_fence_start(Line line, char *marker, int *fence_len, const char **info, size_t *info_len) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  if (*s != '`' && *s != '~') return 0;
  char c = *s;
  int n = 0;
  while (*s == c) {
    ++n;
    ++s;
  }
  if (n < 3) return 0;
  const char *p = s;
  size_t len = strlen(p);
  trim_span(&p, &len);
  if (c == '`') {
    for (size_t i = 0; i < len; ++i) if (p[i] == '`') return 0;
  }
  *marker = c;
  *fence_len = n;
  *info = p;
  *info_len = len;
  return 1;
}

static int is_fence_close(Line line, char marker, int fence_len) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  int n = 0;
  while (*s == marker) {
    ++n;
    ++s;
  }
  if (n < fence_len) return 0;
  while (*s == ' ' || *s == '\t') ++s;
  return *s == '\0';
}

static int parse_blockquote(Line line, const char **rest) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  if (*s != '>') return 0;
  ++s;
  if (*s == ' ') ++s;
  *rest = s;
  return 1;
}

static int parse_list_marker(Line line, int *ordered, int *number, const char **rest, int *task) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  *ordered = 0;
  *number = 1;
  if ((*s == '-' || *s == '*' || *s == '+') && (s[1] == ' ' || s[1] == '\t')) {
    s += 2;
  } else if (isdigit((unsigned char)*s)) {
    int val = 0;
    int digits = 0;
    while (isdigit((unsigned char)*s) && digits < 9) {
      val = val * 10 + (*s - '0');
      ++s;
      ++digits;
    }
    if (!digits || (*s != '.' && *s != ')') || (s[1] != ' ' && s[1] != '\t')) return 0;
    *ordered = 1;
    *number = val;
    s += 2;
  } else {
    return 0;
  }
  while (*s == ' ' || *s == '\t') ++s;
  *task = -1;
  if (s[0] == '[' && (s[1] == ' ' || s[1] == 'x' || s[1] == 'X') && s[2] == ']' && (s[3] == ' ' || s[3] == '\t')) {
    *task = (s[1] == 'x' || s[1] == 'X') ? 1 : 0;
    s += 4;
    while (*s == ' ' || *s == '\t') ++s;
  }
  *rest = s;
  return 1;
}

static int line_has_unescaped_pipe(const char *s) {
  int escape = 0;
  for (; *s; ++s) {
    if (escape) {
      escape = 0;
    } else if (*s == '\\') {
      escape = 1;
    } else if (*s == '|') {
      return 1;
    }
  }
  return 0;
}

static Cells split_pipe_cells(const char *s) {
  Cells cells;
  cells.v = NULL;
  cells.len = NULL;
  cells.n = 0;
  int cap = 0;

  const char *start = s;
  size_t len = strlen(s);
  trim_span(&start, &len);
  const char *end = start + len;
  if (len && *start == '|') ++start;
  while (end > start && (end[-1] == ' ' || end[-1] == '\t')) --end;
  if (end > start && end[-1] == '|') --end;

  const char *cell_start = start;
  int escape = 0;
  for (const char *p = start; p <= end; ++p) {
    int split = (p == end);
    if (!split) {
      if (escape) escape = 0;
      else if (*p == '\\') escape = 1;
      else if (*p == '|') split = 1;
    }
    if (split) {
      const char *cs = cell_start;
      size_t clen = (size_t)(p - cell_start);
      trim_span(&cs, &clen);
      if (cells.n == cap) {
        cap = cap ? cap * 2 : 4;
        cells.v = (char **)xrealloc(cells.v, sizeof(char *) * (size_t)cap);
        cells.len = (size_t *)xrealloc(cells.len, sizeof(size_t) * (size_t)cap);
      }
      cells.v[cells.n] = xstrndup_local(cs, clen);
      cells.len[cells.n] = clen;
      cells.n++;
      cell_start = p + 1;
    }
  }
  return cells;
}

static void free_cells(Cells *c) {
  for (int i = 0; i < c->n; ++i) free(c->v[i]);
  free(c->v);
  free(c->len);
  c->v = NULL;
  c->len = NULL;
  c->n = 0;
}

static int parse_table_delimiter(Line line, char **align_out, int *ncols_out) {
  if (!line_has_unescaped_pipe(line.s)) return 0;
  Cells cells = split_pipe_cells(line.s);
  if (cells.n == 0) {
    free_cells(&cells);
    return 0;
  }
  char *align = (char *)xmalloc((size_t)cells.n);
  for (int i = 0; i < cells.n; ++i) {
    const char *p = cells.v[i];
    size_t n = cells.len[i];
    if (n == 0) {
      free(align);
      free_cells(&cells);
      return 0;
    }
    int left = 0, right = 0, dashes = 0;
    size_t k = 0;
    if (k < n && p[k] == ':') {
      left = 1;
      ++k;
    }
    for (; k < n && p[k] == '-'; ++k) ++dashes;
    if (k < n && p[k] == ':') {
      right = 1;
      ++k;
    }
    while (k < n && (p[k] == ' ' || p[k] == '\t')) ++k;
    if (k != n || dashes < 1) {
      free(align);
      free_cells(&cells);
      return 0;
    }
    align[i] = (left && right) ? 'c' : (right ? 'r' : (left ? 'l' : 'n'));
  }
  *align_out = align;
  *ncols_out = cells.n;
  free_cells(&cells);
  return 1;
}

static int is_table_start(Line *lines, int i, int end) {
  if (i + 1 >= end) return 0;
  if (!line_has_unescaped_pipe(lines[i].s)) return 0;
  char *align = NULL;
  int ncols = 0;
  int ok = parse_table_delimiter(lines[i + 1], &align, &ncols);
  free(align);
  if (!ok) return 0;
  Cells header = split_pipe_cells(lines[i].s);
  ok = header.n == ncols;
  free_cells(&header);
  return ok;
}

static int starts_raw_html(Line line) {
  const char *s = line.s;
  while (*s == ' ' || *s == '\t') ++s;
  if (*s != '<') return 0;
  ++s;
  return isalpha((unsigned char)*s) || *s == '/' || *s == '!' || *s == '?';
}

static int starts_with_case(const char *s, const char *prefix) {
  size_t n = strlen(prefix);
  return ascii_ncasecmp(s, prefix, n) == 0;
}

static int is_indented_code(Line line) {
  return leading_spaces(line.s) >= 4;
}

static int line_looks_math_block(Line line) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  size_t n = strlen(s);
  trim_span(&s, &n);
  return n >= 2 && s[0] == '$' && s[1] == '$';
}

static int is_block_start(Line *lines, int i, int end) {
  if (i >= end) return 0;
  if (is_blank_line(lines[i])) return 1;
  int level;
  const char *content, *rest;
  size_t content_len;
  char marker;
  int fence_len;
  const char *info;
  size_t info_len;
  if (parse_heading(lines[i], &level, &content, &content_len)) return 1;
  if (parse_fence_start(lines[i], &marker, &fence_len, &info, &info_len)) return 1;
  if (line_looks_math_block(lines[i])) return 1;
  if (is_hr(lines[i])) return 1;
  if (parse_blockquote(lines[i], &rest)) return 1;
  int ordered, number, task;
  if (parse_list_marker(lines[i], &ordered, &number, &rest, &task)) return 1;
  if (is_table_start(lines, i, end)) return 1;
  if (starts_raw_html(lines[i])) return 1;
  if (is_indented_code(lines[i])) return 1;
  return 0;
}

static int is_simple_color(const char *s, size_t n) {
  trim_span(&s, &n);
  if (n == 4 || n == 7) {
    if (s[0] != '#') return 0;
    for (size_t i = 1; i < n; ++i) if (!isxdigit((unsigned char)s[i])) return 0;
    return 1;
  }
  if ((n >= 8 && ascii_ncasecmp(s, "rgb(", 4) == 0) || (n >= 9 && ascii_ncasecmp(s, "rgba(", 5) == 0) ||
      (n >= 8 && ascii_ncasecmp(s, "hsl(", 4) == 0) || (n >= 9 && ascii_ncasecmp(s, "hsla(", 5) == 0)) {
    if (s[n - 1] != ')') return 0;
    for (size_t i = 0; i < n; ++i) {
      unsigned char c = (unsigned char)s[i];
      if (isalnum(c) || c == '(' || c == ')' || c == ',' || c == '%' || c == '.' || c == ' ' || c == '\t' || c == '-' || c == '+') continue;
      return 0;
    }
    return 1;
  }
  return 0;
}

static const char *find_substr_n(const char *s, size_t n, const char *needle, size_t start) {
  size_t m = strlen(needle);
  if (!m || start >= n || m > n) return NULL;
  for (size_t i = start; i + m <= n; ++i) {
    if (memcmp(s + i, needle, m) == 0) return s + i;
  }
  return NULL;
}

static size_t autolink_len(const char *s, size_t n, int *needs_https) {
  *needs_https = 0;
  size_t prefix = 0;
  if (n >= 7 && ascii_ncasecmp(s, "http://", 7) == 0) prefix = 7;
  else if (n >= 8 && ascii_ncasecmp(s, "https://", 8) == 0) prefix = 8;
  else if (n >= 4 && ascii_ncasecmp(s, "www.", 4) == 0) {
    prefix = 4;
    *needs_https = 1;
  } else return 0;
  size_t i = prefix;
  while (i < n) {
    unsigned char c = (unsigned char)s[i];
    if (isspace(c) || c == '<' || c == '>' || c == '"' || c == '\'') break;
    ++i;
  }
  while (i > prefix) {
    char c = s[i - 1];
    if (c == '.' || c == ',' || c == ';' || c == ':' || c == '!' || c == '?' || c == ')' || c == ']') --i;
    else break;
  }
  return i > prefix ? i : 0;
}

static size_t email_autolink_len(const char *s, size_t n) {
  size_t at = 0;
  int has_at = 0;
  if (!n || !(isalnum((unsigned char)s[0]) || s[0] == '_' || s[0] == '.' || s[0] == '+' || s[0] == '-')) return 0;
  size_t i = 0;
  for (; i < n; ++i) {
    unsigned char c = (unsigned char)s[i];
    if (c == '@') {
      if (has_at || i == 0) return 0;
      has_at = 1;
      at = i;
    } else if (isalnum(c) || c == '_' || c == '.' || c == '+' || c == '-') {
      continue;
    } else break;
  }
  if (!has_at || i <= at + 3) return 0;
  int dot_after_at = 0;
  for (size_t k = at + 1; k < i; ++k) if (s[k] == '.') dot_after_at = 1;
  while (i && (s[i - 1] == '.' || s[i - 1] == ',' || s[i - 1] == ';' || s[i - 1] == ':')) --i;
  return dot_after_at ? i : 0;
}

static void render_inlines_range(StrBuf *out, const char *s, size_t n);

static void render_code_span(StrBuf *out, const char *s, size_t n) {
  const char *p = s;
  size_t len = n;
  trim_span(&p, &len);
  if (is_simple_color(p, len)) {
    sb_append(out, "<code><span class=\"ColorPreview\" style=\"background-color:");
    append_attr_escaped(out, p, len);
    sb_append(out, "\"></span>");
    append_html_escaped(out, s, n);
    sb_append(out, "</code>");
  } else {
    sb_append(out, "<code>");
    append_html_escaped(out, s, n);
    sb_append(out, "</code>");
  }
}

static void render_link(StrBuf *out, const char *label, size_t label_len, const char *url, size_t url_len) {
  sb_append(out, "<a href=\"");
  append_attr_escaped(out, url, url_len);
  sb_append(out, "\">");
  render_inlines_range(out, label, label_len);
  sb_append(out, "</a>");
}

static void render_image(StrBuf *out, const char *alt, size_t alt_len, const char *url, size_t url_len) {
  sb_append(out, "<img src=\"");
  append_attr_escaped(out, url, url_len);
  sb_append(out, "\" alt=\"");
  append_attr_escaped(out, alt, alt_len);
  sb_append(out, "\">");
}


static const char *find_math_inline_close(const char *s, size_t n, size_t start) {
  int escape = 0;
  for (size_t i = start; i < n; ++i) {
    if (escape) {
      escape = 0;
    } else if (s[i] == '\\') {
      escape = 1;
    } else if (s[i] == '$') {
      return s + i;
    }
  }
  return NULL;
}

static const char *find_math_backtick_close(const char *s, size_t n, size_t start) {
  int escape = 0;
  for (size_t i = start; i + 1 < n; ++i) {
    if (escape) {
      escape = 0;
    } else if (s[i] == '\\') {
      escape = 1;
    } else if (s[i] == '`' && s[i + 1] == '$') {
      return s + i;
    }
  }
  return NULL;
}

static void render_inlines_range(StrBuf *out, const char *s, size_t n) {
  size_t i = 0;
  while (i < n) {
    if (s[i] == '\\' && i + 1 < n) {
      append_html_escaped_char(out, s[i + 1]);
      i += 2;
      continue;
    }

    if (s[i] == '`') {
      const char *close = memchr(s + i + 1, '`', n - i - 1);
      if (close) {
        size_t j = (size_t)(close - s);
        render_code_span(out, s + i + 1, j - i - 1);
        i = j + 1;
        continue;
      }
    }

    if (i + 1 < n && s[i] == '!' && s[i + 1] == '[') {
      const char *mid = memchr(s + i + 2, ']', n - i - 2);
      if (mid && (size_t)(mid - s + 1) < n && mid[1] == '(') {
        const char *end = memchr(mid + 2, ')', n - (size_t)(mid - s + 2));
        if (end) {
          render_image(out, s + i + 2, (size_t)(mid - (s + i + 2)), mid + 2, (size_t)(end - (mid + 2)));
          i = (size_t)(end - s) + 1;
          continue;
        }
      }
    }

    if (s[i] == '[') {
      const char *mid = memchr(s + i + 1, ']', n - i - 1);
      if (mid && (size_t)(mid - s + 1) < n && mid[1] == '(') {
        const char *end = memchr(mid + 2, ')', n - (size_t)(mid - s + 2));
        if (end) {
          render_link(out, s + i + 1, (size_t)(mid - (s + i + 1)), mid + 2, (size_t)(end - (mid + 2)));
          i = (size_t)(end - s) + 1;
          continue;
        }
      }
    }

    if (i + 1 < n && s[i] == '~' && s[i + 1] == '~') {
      const char *close = find_substr_n(s, n, "~~", i + 2);
      if (close) {
        size_t j = (size_t)(close - s);
        sb_append(out, "<del>");
        render_inlines_range(out, s + i + 2, j - i - 2);
        sb_append(out, "</del>");
        i = j + 2;
        continue;
      }
    }

    if (i + 1 < n && ((s[i] == '*' && s[i + 1] == '*') || (s[i] == '_' && s[i + 1] == '_'))) {
      char needle[3] = { s[i], s[i], '\0' };
      const char *close = find_substr_n(s, n, needle, i + 2);
      if (close) {
        size_t j = (size_t)(close - s);
        sb_append(out, "<strong>");
        render_inlines_range(out, s + i + 2, j - i - 2);
        sb_append(out, "</strong>");
        i = j + 2;
        continue;
      }
    }

    if (s[i] == '*' || s[i] == '_') {
      char delim = s[i];
      const char *close = memchr(s + i + 1, delim, n - i - 1);
      if (close && close > s + i + 1) {
        size_t j = (size_t)(close - s);
        sb_append(out, "<em>");
        render_inlines_range(out, s + i + 1, j - i - 1);
        sb_append(out, "</em>");
        i = j + 1;
        continue;
      }
    }

    if (s[i] == '$' && i + 1 < n && s[i + 1] == '`') {
      const char *close = find_math_backtick_close(s, n, i + 2);
      if (close && close > s + i + 2) {
        size_t j = (size_t)(close - s);
        sb_append(out, "<span class=\"math-inline\">$");
        append_html_escaped(out, s + i + 2, j - i - 2);
        sb_append(out, "$</span>");
        i = j + 2;
        continue;
      }
    }

    if (s[i] == '$' && i + 1 < n && s[i + 1] != '$') {
      const char *close = find_math_inline_close(s, n, i + 1);
      if (close && close > s + i + 1) {
        size_t j = (size_t)(close - s);
        sb_append(out, "<span class=\"math-inline\">");
        append_html_escaped(out, s + i, j - i + 1);
        sb_append(out, "</span>");
        i = j + 1;
        continue;
      }
    }
    if (s[i] == '<') {
      const char *close = memchr(s + i + 1, '>', n - i - 1);
      if (close) {
        size_t inner_len = (size_t)(close - (s + i + 1));
        const char *inner = s + i + 1;
        int needs_https = 0;
        size_t alen = autolink_len(inner, inner_len, &needs_https);
        size_t elen = email_autolink_len(inner, inner_len);
        if (alen == inner_len) {
          sb_append(out, "<a href=\"");
          if (needs_https) sb_append(out, "https://");
          append_attr_escaped(out, inner, inner_len);
          sb_append(out, "\">");
          append_html_escaped(out, inner, inner_len);
          sb_append(out, "</a>");
          i = (size_t)(close - s) + 1;
          continue;
        } else if (elen == inner_len) {
          sb_append(out, "<a href=\"mailto:");
          append_attr_escaped(out, inner, inner_len);
          sb_append(out, "\">");
          append_html_escaped(out, inner, inner_len);
          sb_append(out, "</a>");
          i = (size_t)(close - s) + 1;
          continue;
        }
      }
    }

    int needs_https = 0;
    size_t link_len = autolink_len(s + i, n - i, &needs_https);
    if (link_len) {
      sb_append(out, "<a href=\"");
      if (needs_https) sb_append(out, "https://");
      append_attr_escaped(out, s + i, link_len);
      sb_append(out, "\">");
      append_html_escaped(out, s + i, link_len);
      sb_append(out, "</a>");
      i += link_len;
      continue;
    }

    size_t elen = email_autolink_len(s + i, n - i);
    if (elen) {
      sb_append(out, "<a href=\"mailto:");
      append_attr_escaped(out, s + i, elen);
      sb_append(out, "\">");
      append_html_escaped(out, s + i, elen);
      sb_append(out, "</a>");
      i += elen;
      continue;
    }

    append_html_escaped_char(out, s[i]);
    ++i;
  }
}

static void render_inlines(StrBuf *out, const char *s) {
  render_inlines_range(out, s, strlen(s));
}

static int match_alert_line(const char *s, char type[16], const char **rest) {
  while (*s == ' ' || *s == '\t') ++s;
  if (s[0] != '[' || s[1] != '!') return 0;
  s += 2;
  char tmp[16];
  int k = 0;
  while (*s && *s != ']' && k < 15) {
    tmp[k++] = (char)ascii_toupper_int((unsigned char)*s);
    ++s;
  }
  tmp[k] = '\0';
  if (*s != ']') return 0;
  if (strcmp(tmp, "NOTE") && strcmp(tmp, "TIP") && strcmp(tmp, "IMPORTANT") && strcmp(tmp, "WARNING") && strcmp(tmp, "CAUTION")) return 0;
  ++s;
  while (*s == ' ' || *s == '\t') ++s;
  strcpy(type, tmp);
  *rest = s;
  return 1;
}

static const char *alert_label(const char *type) {
  if (strcmp(type, "NOTE") == 0) return "Note";
  if (strcmp(type, "TIP") == 0) return "Tip";
  if (strcmp(type, "IMPORTANT") == 0) return "Important";
  if (strcmp(type, "WARNING") == 0) return "Warning";
  return "Caution";
}

static const char *alert_icon_svg(const char *type) {
  if (strcmp(type, "NOTE") == 0) return "<svg class=\"octicon octicon-info\" viewBox=\"0 0 16 16\" width=\"16\" height=\"16\" aria-hidden=\"true\"><path d=\"M0 8a8 8 0 1 1 16 0A8 8 0 0 1 0 8Zm8-6.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM6.5 7.75A.75.75 0 0 1 7.25 7h1a.75.75 0 0 1 .75.75v2.75h.25a.75.75 0 0 1 0 1.5h-2a.75.75 0 0 1 0-1.5h.25v-2h-.25a.75.75 0 0 1-.75-.75ZM8 6a1 1 0 1 1 0-2 1 1 0 0 1 0 2Z\"></path></svg>";
  if (strcmp(type, "TIP") == 0) return "<svg class=\"octicon octicon-light-bulb\" viewBox=\"0 0 16 16\" width=\"16\" height=\"16\" aria-hidden=\"true\"><path d=\"M8.5 1.5c-2.363 0-4.25 1.887-4.25 4.25 0 1.119.438 2.136 1.152 2.893.56.593.848 1.27.848 1.857V11h4.5v-.5c0-.587.288-1.264.848-1.857A4.235 4.235 0 0 0 12.75 5.75c0-2.363-1.887-4.25-4.25-4.25ZM3 5.75C3 2.559 5.559 0 8.75 0s5.75 2.559 5.75 5.75a5.735 5.735 0 0 1-1.558 3.92c-.486.515-.692.969-.692 1.33v.75a.75.75 0 0 1-.75.75h-6a.75.75 0 0 1-.75-.75V11c0-.361-.206-.815-.692-1.33A5.735 5.735 0 0 1 3 5.75ZM5.75 14a.75.75 0 0 1 .75-.75h4a.75.75 0 0 1 0 1.5h-4a.75.75 0 0 1-.75-.75Zm1 2a.75.75 0 0 1 .75-.75h2a.75.75 0 0 1 0 1.5h-2a.75.75 0 0 1-.75-.75Z\"></path></svg>";
  if (strcmp(type, "IMPORTANT") == 0) return "<svg class=\"octicon octicon-report\" viewBox=\"0 0 16 16\" width=\"16\" height=\"16\" aria-hidden=\"true\"><path d=\"M0 8a8 8 0 1 1 16 0A8 8 0 0 1 0 8Zm8-6.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM8.75 4.75v3.5a.75.75 0 0 1-1.5 0v-3.5a.75.75 0 0 1 1.5 0ZM9 11a1 1 0 1 1-2 0 1 1 0 0 1 2 0Z\"></path></svg>";
  if (strcmp(type, "WARNING") == 0) return "<svg class=\"octicon octicon-alert\" viewBox=\"0 0 16 16\" width=\"16\" height=\"16\" aria-hidden=\"true\"><path d=\"M6.457 1.047c.659-1.234 2.427-1.234 3.086 0l6.082 11.378A1.75 1.75 0 0 1 14.082 15H1.918a1.75 1.75 0 0 1-1.543-2.575Zm1.763.707a.25.25 0 0 0-.44 0L1.698 13.132a.25.25 0 0 0 .22.368h12.164a.25.25 0 0 0 .22-.368Zm.53 3.996v2.5a.75.75 0 0 1-1.5 0v-2.5a.75.75 0 0 1 1.5 0ZM9 11a1 1 0 1 1-2 0 1 1 0 0 1 2 0Z\"></path></svg>";
  return "<svg class=\"octicon octicon-stop\" viewBox=\"0 0 16 16\" width=\"16\" height=\"16\" aria-hidden=\"true\"><path d=\"M4.47.22A.75.75 0 0 1 5 0h6a.75.75 0 0 1 .53.22l4.25 4.25c.141.14.22.331.22.53v6a.75.75 0 0 1-.22.53l-4.25 4.25A.75.75 0 0 1 11 16H5a.75.75 0 0 1-.53-.22L.22 11.53A.75.75 0 0 1 0 11V5a.75.75 0 0 1 .22-.53Zm.84 1.28L1.5 5.31v5.38l3.81 3.81h5.38l3.81-3.81V5.31L10.69 1.5ZM8.75 4.75v3.5a.75.75 0 0 1-1.5 0v-3.5a.75.75 0 0 1 1.5 0ZM9 11a1 1 0 1 1-2 0 1 1 0 0 1 2 0Z\"></path></svg>";
}




static void render_blocks(StrBuf *out, Line *lines, int start, int end, RenderCtx *ctx);

static void append_base64_encoded(StrBuf *out, const char *s, size_t n) {
  static const char tab[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  size_t i = 0;
  while (i + 2 < n) {
    unsigned int v = ((unsigned char)s[i] << 16) | ((unsigned char)s[i + 1] << 8) | (unsigned char)s[i + 2];
    sb_putc(out, tab[(v >> 18) & 63]);
    sb_putc(out, tab[(v >> 12) & 63]);
    sb_putc(out, tab[(v >> 6) & 63]);
    sb_putc(out, tab[v & 63]);
    i += 3;
  }
  if (i < n) {
    unsigned int v = (unsigned char)s[i] << 16;
    int two = (i + 1 < n);
    if (two) v |= (unsigned char)s[i + 1] << 8;
    sb_putc(out, tab[(v >> 18) & 63]);
    sb_putc(out, tab[(v >> 12) & 63]);
    sb_putc(out, two ? tab[(v >> 6) & 63] : '=');
    sb_putc(out, '=');
  }
}



static int math_dollar_line(Line line, const char **content, size_t *content_len, int *closed_same_line) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  size_t n = strlen(s);
  trim_span(&s, &n);
  if (n < 2 || s[0] != '$' || s[1] != '$') return 0;
  const char *p = s + 2;
  size_t m = n - 2;
  *closed_same_line = 0;
  if (m >= 2 && p[m - 2] == '$' && p[m - 1] == '$') {
    m -= 2;
    *closed_same_line = 1;
  }
  trim_span(&p, &m);
  *content = p;
  *content_len = m;
  return 1;
}

static int math_close_line(Line line) {
  const char *s = line.s;
  size_t sp = leading_spaces(s);
  if (sp > 3) return 0;
  s += sp;
  size_t n = strlen(s);
  trim_span(&s, &n);
  return n == 2 && s[0] == '$' && s[1] == '$';
}

static void render_math_dollar_block(StrBuf *out, Line *lines, int *i, int end) {
  const char *content;
  size_t content_len;
  int closed_same_line;
  if (!math_dollar_line(lines[*i], &content, &content_len, &closed_same_line)) return;

  StrBuf math;
  sb_init(&math);
  if (content_len) {
    sb_appendn(&math, content, content_len);
    sb_putc(&math, '\n');
  }

  int j = *i + 1;
  if (!closed_same_line) {
    while (j < end && !math_close_line(lines[j])) {
      sb_append(&math, lines[j].s);
      sb_putc(&math, '\n');
      ++j;
    }
    if (j < end) ++j;
  }

  sb_append(out, "<div class=\"math-display\">$$\n");
  append_html_escaped(out, math.data, math.len);
  if (math.len && math.data[math.len - 1] != '\n') sb_putc(out, '\n');
  sb_append(out, "$$</div>\n");
  sb_free(&math);
  *i = closed_same_line ? *i + 1 : j;
}

static void render_fence(StrBuf *out, const char *info, size_t info_len, const char *code, size_t code_len) {
  const char *p = info;
  size_t n = info_len;
  trim_span(&p, &n);
  size_t lang_len = 0;
  while (lang_len < n && !isspace((unsigned char)p[lang_len])) ++lang_len;

  if (lang_len == 4 && ascii_ncasecmp(p, "math", 4) == 0) {
    sb_append(out, "<div class=\"math-display\">$$\n");
    append_html_escaped(out, code, code_len);
    if (code_len && code[code_len - 1] != '\n') sb_putc(out, '\n');
    sb_append(out, "$$</div>\n");
    return;
  }

  if (lang_len == 7 && ascii_ncasecmp(p, "mermaid", 7) == 0) {
    sb_append(out, "<div class=\"mermaid\">");
    append_html_escaped(out, code, code_len);
    sb_append(out, "</div>\n");
    return;
  }

  if ((lang_len == 7 && ascii_ncasecmp(p, "geojson", 7) == 0) ||
      (lang_len == 8 && ascii_ncasecmp(p, "topojson", 8) == 0)) {
    int is_topo = (lang_len == 8 && ascii_ncasecmp(p, "topojson", 8) == 0);
    sb_append(out, "<div class=\"github-map\" data-ghmd-diagram=\"");
    sb_append(out, is_topo ? "topojson" : "geojson");
    sb_append(out, "\" data-ghmd-source=\"");
    append_base64_encoded(out, code, code_len);
    sb_append(out, "\"><div class=\"diagram-title\">");
    sb_append(out, is_topo ? "TopoJSON" : "GeoJSON");
    sb_append(out, " map preview</div><div class=\"map-canvas\"></div></div>\n");
    return;
  }

  if (lang_len == 3 && ascii_ncasecmp(p, "stl", 3) == 0) {
    sb_append(out, "<div class=\"diagramShell stlShell ghmd2html-stl\" data-ghmd-diagram=\"stl\" data-ghmd-source=\"");
    append_base64_encoded(out, code, code_len);
    sb_append(out, "\"><div class=\"diagramTitle\">STL</div><div class=\"diagramBody\"><canvas class=\"stlCanvas\" aria-label=\"ASCII STL model preview\"></canvas><div class=\"diagramHint\">Drag the shaded model to rotate it.</div></div></div>\n");
    return;
  }

  sb_append(out, "<pre><code");
  if (lang_len) {
    sb_append(out, " class=\"language-");
    append_attr_escaped(out, p, lang_len);
    sb_append(out, "\"");
  }
  sb_append(out, ">");
  append_html_escaped(out, code, code_len);
  sb_append(out, "</code></pre>\n");
}

static void render_table(StrBuf *out, Line *lines, int *i, int end, RenderCtx *ctx) {
  char *align = NULL;
  int ncols = 0;
  if (!parse_table_delimiter(lines[*i + 1], &align, &ncols)) return;
  Cells header = split_pipe_cells(lines[*i].s);

  sb_append(out, "<table>\n<thead>\n<tr>");
  for (int c = 0; c < ncols; ++c) {
    sb_append(out, "<th");
    if (align[c] == 'l') sb_append(out, " align=\"left\"");
    else if (align[c] == 'c') sb_append(out, " align=\"center\"");
    else if (align[c] == 'r') sb_append(out, " align=\"right\"");
    sb_append(out, ">");
    if (c < header.n) render_inlines_range(out, header.v[c], header.len[c]);
    sb_append(out, "</th>");
  }
  sb_append(out, "</tr>\n</thead>\n<tbody>\n");

  int row = *i + 2;
  while (row < end && !is_blank_line(lines[row]) && line_has_unescaped_pipe(lines[row].s)) {
    Cells cells = split_pipe_cells(lines[row].s);
    sb_append(out, "<tr>");
    for (int c = 0; c < ncols; ++c) {
      sb_append(out, "<td");
      if (align[c] == 'l') sb_append(out, " align=\"left\"");
      else if (align[c] == 'c') sb_append(out, " align=\"center\"");
      else if (align[c] == 'r') sb_append(out, " align=\"right\"");
      sb_append(out, ">");
      if (c < cells.n) render_inlines_range(out, cells.v[c], cells.len[c]);
      sb_append(out, "</td>");
    }
    sb_append(out, "</tr>\n");
    free_cells(&cells);
    ++row;
  }
  sb_append(out, "</tbody>\n</table>\n");
  free(align);
  free_cells(&header);
  *i = row;
  (void)ctx;
}

static void render_blockquote(StrBuf *out, Line *lines, int *i, int end, RenderCtx *ctx) {
  StrBuf inner;
  sb_init(&inner);
  const char *rest;
  char detected_type[16];
  const char *detected_after_marker = NULL;
  int alert_like = parse_blockquote(lines[*i], &rest) && match_alert_line(rest, detected_type, &detected_after_marker);
  int j = *i;
  while (j < end) {
    if (parse_blockquote(lines[j], &rest)) {
      char next_type[16];
      const char *next_after_marker = NULL;
      if (alert_like && j > *i && match_alert_line(rest, next_type, &next_after_marker)) {
        /*
         * GitHub treats a later alert marker as a new alert block rather than
         * ordinary text inside the previous alert.  This also handles the
         * compact form used in GitHub's documentation, where two alert markers
         * can occur in consecutive blockquote lines.
         */
        break;
      }
      sb_append(&inner, rest);
      sb_putc(&inner, '\n');
      ++j;
    } else {
      /*
       * A genuinely blank source line between two blockquote groups should
       * split the groups.  This matters for consecutive GitHub alerts:
       *
       *   > [!NOTE]
       *   > ...
       *
       *   > [!TIP]
       *   > ...
       *
       * The bundled reference editor post-processes each resulting blockquote
       * independently. Quoted blank lines, written as a bare `>`, still remain
       * inside the current blockquote because parse_blockquote() handles them
       * above.
       */
      break;
    }
  }

  Lines bq = split_lines(sb_cstr(&inner));
  int first = 0;
  while (first < bq.n && is_blank_line(bq.v[first])) ++first;
  char type[16];
  const char *after_marker = NULL;
  if (first < bq.n && match_alert_line(bq.v[first].s, type, &after_marker)) {
    sb_append(out, "<blockquote class=\"markdown-alert markdown-alert-");
    for (const char *p = type; *p; ++p) sb_putc(out, (char)ascii_tolower_int((unsigned char)*p));
    sb_append(out, "\">\n<p class=\"markdown-alert-title\">");
    sb_append(out, alert_icon_svg(type));
    sb_append(out, alert_label(type));
    sb_append(out, "</p>\n");
    if (*after_marker) {
      bq.v[first].s = (char *)after_marker;
      bq.v[first].len = strlen(after_marker);
      render_blocks(out, bq.v, first, bq.n, ctx);
    } else {
      render_blocks(out, bq.v, first + 1, bq.n, ctx);
    }
    sb_append(out, "</blockquote>\n");
  } else {
    sb_append(out, "<blockquote>\n");
    render_blocks(out, bq.v, 0, bq.n, ctx);
    sb_append(out, "</blockquote>\n");
  }
  free_lines(&bq);
  sb_free(&inner);
  *i = j;
}

static void render_list(StrBuf *out, Line *lines, int *i, int end, RenderCtx *ctx) {
  int ordered, first_num, task;
  const char *rest;
  if (!parse_list_marker(lines[*i], &ordered, &first_num, &rest, &task)) return;
  int j = *i;
  int any_task = 0;
  while (j < end) {
    int o2, num2, task2;
    const char *r2;
    if (!parse_list_marker(lines[j], &o2, &num2, &r2, &task2) || o2 != ordered) break;
    if (task2 >= 0) any_task = 1;
    ++j;
  }

  if (ordered) {
    if (first_num != 1) sb_appendf(out, "<ol start=\"%d\">\n", first_num);
    else sb_append(out, "<ol>\n");
  } else {
    sb_append(out, any_task ? "<ul class=\"contains-task-list\">\n" : "<ul>\n");
  }

  for (int k = *i; k < j; ++k) {
    int o2, num2, task2;
    const char *r2;
    parse_list_marker(lines[k], &o2, &num2, &r2, &task2);
    if (task2 >= 0) sb_append(out, "<li class=\"task-list-item\">");
    else sb_append(out, "<li>");
    if (task2 >= 0) {
      sb_append(out, "<input type=\"checkbox\" class=\"task-list-item-checkbox\" disabled");
      if (task2) sb_append(out, " checked");
      sb_append(out, "> ");
    }
    render_inlines(out, r2);
    sb_append(out, "</li>\n");
  }
  sb_append(out, ordered ? "</ol>\n" : "</ul>\n");
  *i = j;
  (void)ctx;
}

static void render_indented_code(StrBuf *out, Line *lines, int *i, int end) {
  StrBuf code;
  sb_init(&code);
  int j = *i;
  while (j < end && (is_blank_line(lines[j]) || is_indented_code(lines[j]))) {
    const char *s = lines[j].s;
    if (leading_spaces(s) >= 4) s += 4;
    sb_append(&code, s);
    sb_putc(&code, '\n');
    ++j;
  }
  sb_append(out, "<pre><code>");
  append_html_escaped(out, code.data, code.len);
  sb_append(out, "</code></pre>\n");
  sb_free(&code);
  *i = j;
}

static int line_contains_case(const char *s, const char *needle) {
  size_t n = strlen(s), m = strlen(needle);
  if (m > n) return 0;
  for (size_t i = 0; i + m <= n; ++i) if (ascii_ncasecmp(s + i, needle, m) == 0) return 1;
  return 0;
}

static void render_raw_html(StrBuf *out, Line *lines, int *i, int end, RenderCtx *ctx) {
  const char *s = lines[*i].s;
  while (*s == ' ' || *s == '\t') ++s;
  if (starts_with_case(s, "<details")) {
    sb_append(out, lines[*i].s);
    sb_putc(out, '\n');
    int j = *i + 1;
    int inner_start = j;
    while (j < end && !line_contains_case(lines[j].s, "</details>")) ++j;
    render_blocks(out, lines, inner_start, j, ctx);
    if (j < end) {
      sb_append(out, lines[j].s);
      sb_putc(out, '\n');
      ++j;
    }
    *i = j;
    return;
  }
  sb_append(out, lines[*i].s);
  sb_putc(out, '\n');
  *i += 1;
}

static void render_paragraph(StrBuf *out, Line *lines, int *i, int end) {
  StrBuf para;
  sb_init(&para);
  int j = *i;
  while (j < end && !is_blank_line(lines[j]) && !is_block_start(lines, j, end)) {
    const char *s = lines[j].s;
    size_t n = strlen(s);
    trim_span(&s, &n);
    if (para.len) sb_putc(&para, ' ');
    sb_appendn(&para, s, n);
    ++j;
  }
  if (j == *i) {
    const char *s = lines[j].s;
    size_t n = strlen(s);
    trim_span(&s, &n);
    sb_appendn(&para, s, n);
    ++j;
  }
  sb_append(out, "<p>");
  render_inlines_range(out, para.data, para.len);
  sb_append(out, "</p>\n");
  sb_free(&para);
  *i = j;
}

static void render_blocks(StrBuf *out, Line *lines, int start, int end, RenderCtx *ctx) {
  int i = start;
  while (i < end) {
    if (is_blank_line(lines[i])) {
      ++i;
      continue;
    }


    const char *math_content;
    size_t math_content_len;
    int math_closed;
    if (math_dollar_line(lines[i], &math_content, &math_content_len, &math_closed)) {
      render_math_dollar_block(out, lines, &i, end);
      continue;
    }


    char marker;
    int fence_len;
    const char *info;
    size_t info_len;
    if (parse_fence_start(lines[i], &marker, &fence_len, &info, &info_len)) {
      StrBuf code;
      sb_init(&code);
      int j = i + 1;
      while (j < end && !is_fence_close(lines[j], marker, fence_len)) {
        sb_append(&code, lines[j].s);
        sb_putc(&code, '\n');
        ++j;
      }
      render_fence(out, info, info_len, code.data, code.len);
      sb_free(&code);
      i = (j < end) ? j + 1 : j;
      continue;
    }

    int level;
    const char *content;
    size_t content_len;
    if (parse_heading(lines[i], &level, &content, &content_len)) {
      char *slug = unique_slug(ctx, content, content_len);
      sb_appendf(out, "<h%d id=\"", level);
      append_attr_escaped(out, slug, strlen(slug));
      sb_append(out, "\">");
      render_inlines_range(out, content, content_len);
      sb_appendf(out, "</h%d>\n", level);
      free(slug);
      ++i;
      continue;
    }

    if (is_hr(lines[i])) {
      sb_append(out, "<hr>\n");
      ++i;
      continue;
    }

    if (is_table_start(lines, i, end)) {
      render_table(out, lines, &i, end, ctx);
      continue;
    }

    const char *rest;
    if (parse_blockquote(lines[i], &rest)) {
      render_blockquote(out, lines, &i, end, ctx);
      continue;
    }

    int ordered, number, task;
    if (parse_list_marker(lines[i], &ordered, &number, &rest, &task)) {
      render_list(out, lines, &i, end, ctx);
      continue;
    }

    if (is_indented_code(lines[i])) {
      render_indented_code(out, lines, &i, end);
      continue;
    }

    if (starts_raw_html(lines[i])) {
      render_raw_html(out, lines, &i, end, ctx);
      continue;
    }

    render_paragraph(out, lines, &i, end);
  }
}

static void append_document_prefix(StrBuf *out) {
  sb_append(out, "<!doctype html>\n");
  sb_append(out, "<html lang=\"en\">\n");
  sb_append(out, "<head>\n");
  sb_append(out, "<meta charset=\"utf-8\">\n");
  sb_append(out, "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n");
  sb_append(out, "<meta name=\"generator\" content=\"ghmd2html\">\n");
  sb_append(out, "<title>GitHub Markdown</title>\n");
  sb_append(out, "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/github-markdown-css@5.9.0/github-markdown.css\">\n");
  sb_append(out, "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/@highlightjs/cdn-assets@11.11.1/styles/github.min.css\" media=\"(prefers-color-scheme: light)\">\n");
  sb_append(out, "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/@highlightjs/cdn-assets@11.11.1/styles/github-dark.min.css\" media=\"(prefers-color-scheme: dark)\">\n");
  sb_append(out, "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.css\">\n");
  sb_append(out, "<script>\n");
  sb_append(out, "window.MathJax = {\n");
  sb_append(out, "  tex: { inlineMath: [['$', '$']], displayMath: [['$$', '$$']], processEscapes: true },\n");
  sb_append(out, "  options: { skipHtmlTags: ['script', 'noscript', 'style', 'textarea', 'pre', 'code'] },\n");
  sb_append(out, "  startup: { typeset: false }\n");
  sb_append(out, "};\n");
  sb_append(out, "</script>\n");
  sb_append(out, "<script defer src=\"https://cdn.jsdelivr.net/npm/mathjax/es5/tex-chtml.js\"></script>\n");
  sb_append(out, "<script defer src=\"https://cdn.jsdelivr.net/npm/@highlightjs/cdn-assets@11.11.1/highlight.min.js\"></script>\n");
  sb_append(out, "<script defer src=\"https://cdn.jsdelivr.net/npm/mermaid@11.15.0/dist/mermaid.min.js\"></script>\n");
  sb_append(out, "<script defer src=\"https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.js\"></script>\n");
  sb_append(out, "<script defer src=\"https://cdn.jsdelivr.net/npm/topojson-client@3.1.0/dist/topojson-client.min.js\"></script>\n");
  sb_append(out, "<style>\n");
  sb_append(out, ":root{color-scheme:light dark;--border:#d0d7de;--bg:#f6f8fa;--panel:#ffffff;--panel-subtle:#f6f8fa;--text:#24292f;--muted:#57606a;--code:#f6f8fa;--accent:#0969da;--danger:#cf222e}\n");
  sb_append(out, "@media(prefers-color-scheme:dark){:root{--border:#30363d;--bg:#0d1117;--panel:#0d1117;--panel-subtle:#161b22;--text:#e6edf3;--muted:#8b949e;--code:#161b22;--accent:#58a6ff;--danger:#ff7b72}}\n");
  sb_append(out, "body{margin:0;background:var(--bg);color:var(--text);font:16px/1.5 -apple-system,BlinkMacSystemFont,\"Segoe UI\",\"Noto Sans\",Helvetica,Arial,sans-serif,\"Apple Color Emoji\",\"Segoe UI Emoji\"}\n");
  sb_append(out, ".markdown-body{box-sizing:border-box;min-width:200px;max-width:980px;margin:0 auto;padding:45px;background:var(--panel)}\n");
  sb_append(out, "@media(max-width:767px){.markdown-body{padding:15px}}\n");
  sb_append(out, ".markdown-body pre code.hljs{padding:0;background:transparent}.markdown-body pre code{padding:0;background:transparent}.markdown-body .contains-task-list{padding-left:1.5em}.markdown-body .task-list-item{list-style-type:disc}.markdown-body .task-list-item-checkbox{margin:0 .35em .25em 0;vertical-align:middle}\n");
  sb_append(out, ".markdown-body blockquote.markdown-alert{color:inherit}.markdown-body .markdown-alert{padding:.5rem 1rem;margin-bottom:16px;color:inherit;border-left:.25em solid var(--border)}.markdown-body .markdown-alert>:first-child{margin-top:0}.markdown-body .markdown-alert>:last-child{margin-bottom:0}.markdown-body .markdown-alert-title{display:flex;align-items:center;margin-bottom:8px;font-weight:500;line-height:1}.markdown-body .markdown-alert-title .octicon{display:inline-block;overflow:visible!important;vertical-align:text-bottom;fill:currentColor;margin-right:8px;flex:none}.markdown-body .markdown-alert-note{border-left-color:#0969da}.markdown-body .markdown-alert-note .markdown-alert-title{color:#0969da}.markdown-body .markdown-alert-tip{border-left-color:#1a7f37}.markdown-body .markdown-alert-tip .markdown-alert-title{color:#1a7f37}.markdown-body .markdown-alert-important{border-left-color:#8250df}.markdown-body .markdown-alert-important .markdown-alert-title{color:#8250df}.markdown-body .markdown-alert-warning{border-left-color:#9a6700}.markdown-body .markdown-alert-warning .markdown-alert-title{color:#9a6700}.markdown-body .markdown-alert-caution{border-left-color:#cf222e}.markdown-body .markdown-alert-caution .markdown-alert-title{color:#cf222e}\n");
  sb_append(out, "@media(prefers-color-scheme:dark){.markdown-body .markdown-alert-note{border-left-color:#4493f8}.markdown-body .markdown-alert-note .markdown-alert-title{color:#4493f8}.markdown-body .markdown-alert-tip{border-left-color:#3fb950}.markdown-body .markdown-alert-tip .markdown-alert-title{color:#3fb950}.markdown-body .markdown-alert-important{border-left-color:#ab7df8}.markdown-body .markdown-alert-important .markdown-alert-title{color:#ab7df8}.markdown-body .markdown-alert-warning{border-left-color:#d29922}.markdown-body .markdown-alert-warning .markdown-alert-title{color:#d29922}.markdown-body .markdown-alert-caution{border-left-color:#f85149}.markdown-body .markdown-alert-caution .markdown-alert-title{color:#f85149}}\n");
  sb_append(out, ".markdown-body code .ColorPreview,.markdown-body .ColorPreview{display:inline-block;width:.75em;height:.75em;margin-right:.25em;border:1px solid var(--border);border-radius:50%;vertical-align:-.08em}.math-display{overflow-x:auto}.math-inline{white-space:nowrap}\n");
  sb_append(out, ".diagramShell{margin:16px 0;border:1px solid var(--border);border-radius:8px;overflow:hidden;background:var(--panel-subtle)}.diagramTitle{display:flex;align-items:center;justify-content:space-between;gap:8px;padding:7px 10px;border-bottom:1px solid var(--border);color:var(--muted);font-size:12px;font-weight:600}.diagramBody{padding:10px;overflow:auto}.diagramBody svg,.diagramBody canvas{display:block;max-width:100%;margin:0 auto;background:var(--panel);border-radius:6px}.diagramBody canvas.stlCanvas{width:100%;height:360px;cursor:grab;touch-action:none}.diagramBody canvas.stlCanvas:active{cursor:grabbing}.diagramHint{color:var(--muted);font-size:12px;margin-top:8px;text-align:center}.diagramError{color:var(--danger);font-size:13px;white-space:pre-wrap}\n");
  sb_append(out, ".mermaid{display:flex;justify-content:center;margin:16px 0;padding:12px;border:1px solid var(--border);border-radius:8px;background:var(--panel-subtle);overflow:auto;white-space:pre}\n");
  sb_append(out, ".markdown-body .github-map{margin:16px 0;border:1px solid var(--border);border-radius:8px;overflow:hidden;background:var(--bg)}.markdown-body .github-map .diagram-title{display:flex;align-items:center;gap:8px;padding:8px 12px;border-bottom:1px solid var(--border);color:var(--muted);font-size:12px;font-weight:600;background:var(--panel-subtle)}.markdown-body .github-map .map-canvas{width:100%;height:320px;min-height:260px;position:relative;background:#ddd}.markdown-body .github-map .leaflet-container{width:100%;height:100%;max-width:none!important;max-height:none!important;margin:0!important;padding:0!important;border:0!important;border-radius:0!important;background:#ddd!important;overflow:hidden;isolation:isolate}.markdown-body .github-map .leaflet-pane,.markdown-body .github-map .leaflet-layer,.markdown-body .github-map .leaflet-map-pane,.markdown-body .github-map .leaflet-tile-pane,.markdown-body .github-map .leaflet-tile-container,.markdown-body .github-map .leaflet-overlay-pane,.markdown-body .github-map .leaflet-marker-pane,.markdown-body .github-map .leaflet-shadow-pane,.markdown-body .github-map .leaflet-tooltip-pane,.markdown-body .github-map .leaflet-popup-pane{max-width:none!important;max-height:none!important;margin:0!important;padding:0!important;background:transparent!important;border:0!important;border-radius:0!important;box-shadow:none!important}.markdown-body .github-map .leaflet-container img,.markdown-body .github-map .leaflet-container svg,.markdown-body .github-map .leaflet-container canvas,.markdown-body .github-map .leaflet-tile,.markdown-body .github-map .leaflet-marker-icon,.markdown-body .github-map .leaflet-marker-shadow{max-width:none!important;max-height:none!important;margin:0!important;padding:0!important;border:0!important;border-radius:0!important;background:transparent!important;box-sizing:content-box!important}.markdown-body .github-map .github-map-div-marker svg{display:block!important;width:25px!important;height:41px!important;max-width:none!important;max-height:none!important;overflow:visible!important;background:transparent!important}\n");
  sb_append(out, "</style>\n");
  sb_append(out, "</head>\n");
  sb_append(out, "<body>\n");
  sb_append(out, "<article class=\"markdown-body\">\n");
}

static void append_document_suffix(StrBuf *out) {
  sb_append(out, "</article>\n");
  sb_append(out, "<script>\n");
  sb_append(out, "(function(){\n");
  sb_append(out, "'use strict';\n");
  sb_append(out, "function decodeB64(s){\n");
  sb_append(out, "  try{\n");
  sb_append(out, "    var b=atob(s||'');\n");
  sb_append(out, "    if(window.TextDecoder){\n");
  sb_append(out, "      var a=new Uint8Array(b.length);\n");
  sb_append(out, "      for(var i=0;i<b.length;i++) a[i]=b.charCodeAt(i);\n");
  sb_append(out, "      return new TextDecoder('utf-8').decode(a);\n");
  sb_append(out, "    }\n");
  sb_append(out, "    return decodeURIComponent(Array.prototype.map.call(b,function(c){return '%'+('00'+c.charCodeAt(0).toString(16)).slice(-2);}).join(''));\n");
  sb_append(out, "  }catch(e){return '';}\n");
  sb_append(out, "}\n");
  sb_append(out, "function clearNode(n){while(n&&n.firstChild)n.removeChild(n.firstChild);}\n");
  sb_append(out, "function diagramError(node,title,err){\n");
  sb_append(out, "  node.className='diagramShell';\n");
  sb_append(out, "  clearNode(node);\n");
  sb_append(out, "  var head=document.createElement('div'); head.className='diagramTitle'; head.textContent=title;\n");
  sb_append(out, "  var body=document.createElement('div'); body.className='diagramBody';\n");
  sb_append(out, "  var msg=document.createElement('div'); msg.className='diagramError'; msg.textContent=(err&&err.message)?err.message:String(err);\n");
  sb_append(out, "  body.appendChild(msg); node.appendChild(head); node.appendChild(body);\n");
  sb_append(out, "}\n");
  sb_append(out, "function highlightCode(){\n");
  sb_append(out, "  if(!window.hljs) return;\n");
  sb_append(out, "  document.querySelectorAll('pre code').forEach(function(code){\n");
  sb_append(out, "    if(/language-(mermaid|geojson|topojson|stl|math)\\b/.test(code.className||'')) return;\n");
  sb_append(out, "    try{window.hljs.highlightElement(code);}catch(_){}\n");
  sb_append(out, "  });\n");
  sb_append(out, "}\n");
  sb_append(out, "function typesetMath(){\n");
  sb_append(out, "  if(window.MathJax && MathJax.typesetPromise) MathJax.typesetPromise([document.querySelector('.markdown-body')]).catch(function(){});\n");
  sb_append(out, "}\n");
  sb_append(out, "function renderMermaid(){\n");
  sb_append(out, "  if(!window.mermaid) return;\n");
  sb_append(out, "  try{\n");
  sb_append(out, "    mermaid.initialize({startOnLoad:false,securityLevel:'strict',theme:matchMedia('(prefers-color-scheme: dark)').matches?'dark':'default'});\n");
  sb_append(out, "    mermaid.run({querySelector:'.mermaid'}).catch(function(err){\n");
  sb_append(out, "      document.querySelectorAll('.mermaid').forEach(function(n){n.textContent='Mermaid render error: '+((err&&err.message)?err.message:String(err));});\n");
  sb_append(out, "    });\n");
  sb_append(out, "  }catch(err){\n");
  sb_append(out, "    document.querySelectorAll('.mermaid').forEach(function(n){n.textContent='Mermaid render error: '+err.message;});\n");
  sb_append(out, "  }\n");
  sb_append(out, "}\n");
  sb_append(out, "function markerSvg(){\n");
  sb_append(out, "  return '<svg viewBox=\"0 0 25 41\" xmlns=\"http://www.w3.org/2000/svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M12.5 0C5.596 0 0 5.596 0 12.5c0 8.839 12.5 28.5 12.5 28.5S25 21.339 25 12.5C25 5.596 19.404 0 12.5 0z\" fill=\"#2a81cb\" stroke=\"#1b4f8f\" stroke-width=\"1\"/><path d=\"M12.5 1.5c6.075 0 11 4.925 11 11 0 7.1-8.626 21.932-11 25.868C10.126 34.432 1.5 19.6 1.5 12.5c0-6.075 4.925-11 11-11z\" fill=\"#3d9be9\" opacity=\"0.55\"/><circle cx=\"12.5\" cy=\"12.5\" r=\"5\" fill=\"#fff\" stroke=\"#1b4f8f\" stroke-width=\"0.75\"/></svg>';\n");
  sb_append(out, "}\n");
  sb_append(out, "function markerIcon(){\n");
  sb_append(out, "  return window.L.divIcon({className:'github-map-div-marker',html:markerSvg(),iconSize:[25,41],iconAnchor:[12,41],popupAnchor:[1,-34],tooltipAnchor:[16,-28]});\n");
  sb_append(out, "}\n");
  sb_append(out, "function extractGeoGeometries(obj){\n");
  sb_append(out, "  if(!obj) return [];\n");
  sb_append(out, "  if(obj.type==='FeatureCollection') return (obj.features||[]).flatMap(extractGeoGeometries);\n");
  sb_append(out, "  if(obj.type==='Feature') return extractGeoGeometries(obj.geometry);\n");
  sb_append(out, "  if(obj.type==='GeometryCollection') return (obj.geometries||[]).flatMap(extractGeoGeometries);\n");
  sb_append(out, "  if(['Point','MultiPoint','LineString','MultiLineString','Polygon','MultiPolygon'].indexOf(obj.type)>=0) return [obj];\n");
  sb_append(out, "  return [];\n");
  sb_append(out, "}\n");
  sb_append(out, "function allCoordsFromGeometry(geom,out){\n");
  sb_append(out, "  out=out||[];\n");
  sb_append(out, "  function recur(coords){\n");
  sb_append(out, "    if(!Array.isArray(coords)) return;\n");
  sb_append(out, "    if(typeof coords[0]==='number' && typeof coords[1]==='number') out.push([coords[0],coords[1]]);\n");
  sb_append(out, "    else coords.forEach(recur);\n");
  sb_append(out, "  }\n");
  sb_append(out, "  recur(geom.coordinates); return out;\n");
  sb_append(out, "}\n");
  sb_append(out, "function drawGeometries(geoms){\n");
  sb_append(out, "  var width=680,height=360,pad=24;\n");
  sb_append(out, "  var svg=document.createElementNS('http://www.w3.org/2000/svg','svg');\n");
  sb_append(out, "  svg.setAttribute('viewBox','0 0 '+width+' '+height); svg.setAttribute('width',String(width)); svg.setAttribute('height',String(height)); svg.setAttribute('role','img');\n");
  sb_append(out, "  var bg=document.createElementNS(svg.namespaceURI,'rect'); bg.setAttribute('x','0'); bg.setAttribute('y','0'); bg.setAttribute('width',String(width)); bg.setAttribute('height',String(height)); bg.setAttribute('fill','transparent'); svg.appendChild(bg);\n");
  sb_append(out, "  var coords=[]; geoms.forEach(function(g){coords=coords.concat(allCoordsFromGeometry(g));});\n");
  sb_append(out, "  if(!coords.length){var t=document.createElementNS(svg.namespaceURI,'text');t.setAttribute('x',String(width/2));t.setAttribute('y',String(height/2));t.setAttribute('text-anchor','middle');t.setAttribute('fill','currentColor');t.textContent='No drawable coordinates found';svg.appendChild(t);return svg;}\n");
  sb_append(out, "  var minX=Math.min.apply(null,coords.map(function(c){return c[0];})),maxX=Math.max.apply(null,coords.map(function(c){return c[0];}));\n");
  sb_append(out, "  var minY=Math.min.apply(null,coords.map(function(c){return c[1];})),maxY=Math.max.apply(null,coords.map(function(c){return c[1];}));\n");
  sb_append(out, "  if(minX===maxX){minX-=0.01;maxX+=0.01;} if(minY===maxY){minY-=0.01;maxY+=0.01;}\n");
  sb_append(out, "  var scale=Math.min((width-2*pad)/(maxX-minX),(height-2*pad)/(maxY-minY));\n");
  sb_append(out, "  function project(p){return [pad+(p[0]-minX)*scale,height-pad-(p[1]-minY)*scale];}\n");
  sb_append(out, "  function pathFor(points){return points.map(function(p,i){var q=project(p);return (i?'L':'M')+q[0].toFixed(2)+' '+q[1].toFixed(2);}).join(' ');}\n");
  sb_append(out, "  function drawLine(points,close){var path=document.createElementNS(svg.namespaceURI,'path');path.setAttribute('d',pathFor(points)+(close?' Z':''));path.setAttribute('fill',close?'rgba(47,129,247,.12)':'none');path.setAttribute('stroke','currentColor');path.setAttribute('stroke-width','2');path.setAttribute('vector-effect','non-scaling-stroke');svg.appendChild(path);}\n");
  sb_append(out, "  function drawPoint(point){var q=project(point),c=document.createElementNS(svg.namespaceURI,'circle');c.setAttribute('cx',q[0].toFixed(2));c.setAttribute('cy',q[1].toFixed(2));c.setAttribute('r','5');c.setAttribute('fill','currentColor');svg.appendChild(c);}\n");
  sb_append(out, "  geoms.forEach(function(g){\n");
  sb_append(out, "    if(g.type==='Point') drawPoint(g.coordinates);\n");
  sb_append(out, "    if(g.type==='MultiPoint') g.coordinates.forEach(drawPoint);\n");
  sb_append(out, "    if(g.type==='LineString') drawLine(g.coordinates,false);\n");
  sb_append(out, "    if(g.type==='MultiLineString') g.coordinates.forEach(function(line){drawLine(line,false);});\n");
  sb_append(out, "    if(g.type==='Polygon') g.coordinates.forEach(function(ring){drawLine(ring,true);});\n");
  sb_append(out, "    if(g.type==='MultiPolygon') g.coordinates.forEach(function(poly){poly.forEach(function(ring){drawLine(ring,true);});});\n");
  sb_append(out, "  });\n");
  sb_append(out, "  return svg;\n");
  sb_append(out, "}\n");
  sb_append(out, "function topoToGeoGeometries(topology){\n");
  sb_append(out, "  if(!topology || topology.type!=='Topology') throw new Error('Expected a TopoJSON Topology object.');\n");
  sb_append(out, "  var transform=topology.transform||null;\n");
  sb_append(out, "  function transformPoint(point){if(!transform || !Array.isArray(point)) return point;return [point[0]*transform.scale[0]+transform.translate[0],point[1]*transform.scale[1]+transform.translate[1]];}\n");
  sb_append(out, "  function decodeArc(arc){var x=0,y=0;return arc.map(function(pair){x+=pair[0];y+=pair[1];return transformPoint([x,y]);});}\n");
  sb_append(out, "  var arcs=(topology.arcs||[]).map(decodeArc);\n");
  sb_append(out, "  function lineForIndex(idx){return idx>=0?(arcs[idx]||[]):(arcs[~idx]||[]).slice().reverse();}\n");
  sb_append(out, "  function stitch(ids){var out=[];(ids||[]).forEach(function(idx,i){var line=lineForIndex(idx);out=out.concat(i?line.slice(1):line);});return out;}\n");
  sb_append(out, "  var out=[];\n");
  sb_append(out, "  function convert(geom){\n");
  sb_append(out, "    if(!geom) return;\n");
  sb_append(out, "    if(geom.type==='GeometryCollection') return (geom.geometries||[]).forEach(convert);\n");
  sb_append(out, "    if(geom.type==='LineString') out.push({type:'LineString',coordinates:stitch(geom.arcs||[])});\n");
  sb_append(out, "    if(geom.type==='MultiLineString') out.push({type:'MultiLineString',coordinates:(geom.arcs||[]).map(stitch)});\n");
  sb_append(out, "    if(geom.type==='Polygon') out.push({type:'Polygon',coordinates:(geom.arcs||[]).map(stitch)});\n");
  sb_append(out, "    if(geom.type==='MultiPolygon') out.push({type:'MultiPolygon',coordinates:(geom.arcs||[]).map(function(poly){return poly.map(stitch);})});\n");
  sb_append(out, "    if(geom.type==='Point') out.push({type:'Point',coordinates:transformPoint(geom.coordinates)});\n");
  sb_append(out, "    if(geom.type==='MultiPoint') out.push({type:'MultiPoint',coordinates:(geom.coordinates||[]).map(transformPoint)});\n");
  sb_append(out, "  }\n");
  sb_append(out, "  Object.keys(topology.objects||{}).forEach(function(k){convert(topology.objects[k]);});\n");
  sb_append(out, "  return out;\n");
  sb_append(out, "}\n");
  sb_append(out, "function renderLeafletMap(container,geojson){\n");
  sb_append(out, "  clearNode(container);\n");
  sb_append(out, "  var map=L.map(container,{scrollWheelZoom:false,attributionControl:true});\n");
  sb_append(out, "  L.tileLayer('https://tile.openstreetmap.org/{z}/{x}/{y}.png',{maxZoom:19,attribution:'&copy; OpenStreetMap contributors'}).addTo(map);\n");
  sb_append(out, "  var layer=L.geoJSON(geojson,{pointToLayer:function(feature,latlng){return L.marker(latlng,{icon:markerIcon(),alt:'',title:(feature&&feature.properties&&(feature.properties.name||feature.properties.title||feature.properties.id))||''});}}).addTo(map);\n");
  sb_append(out, "  var bounds=layer.getBounds&&layer.getBounds();\n");
  sb_append(out, "  function fit(){map.invalidateSize();if(bounds&&bounds.isValid&&bounds.isValid()){var ne=bounds.getNorthEast&&bounds.getNorthEast(),sw=bounds.getSouthWest&&bounds.getSouthWest();if(ne&&sw&&ne.equals(sw))map.setView(bounds.getCenter(),13);else map.fitBounds(bounds.pad(0.25));}else map.setView([0,0],2);}\n");
  sb_append(out, "  fit(); requestAnimationFrame(fit); setTimeout(fit,50); setTimeout(function(){map.invalidateSize();},250);\n");
  sb_append(out, "}\n");
  sb_append(out, "function renderMaps(){\n");
  sb_append(out, "  document.querySelectorAll('.github-map[data-ghmd-diagram]').forEach(function(w){\n");
  sb_append(out, "    var isTopo=w.getAttribute('data-ghmd-diagram')==='topojson';\n");
  sb_append(out, "    var title=isTopo?'TopoJSON':'GeoJSON';\n");
  sb_append(out, "    try{\n");
  sb_append(out, "      var source=decodeB64(w.getAttribute('data-ghmd-source'));\n");
  sb_append(out, "      var json=JSON.parse(source);\n");
  sb_append(out, "      var geo=json;\n");
  sb_append(out, "      if(isTopo){\n");
  sb_append(out, "        if(window.topojson && json.objects){var key=Object.keys(json.objects)[0];if(!key)throw new Error('TopoJSON has no objects.');geo=topojson.feature(json,json.objects[key]);}\n");
  sb_append(out, "        else geo={type:'GeometryCollection',geometries:topoToGeoGeometries(json)};\n");
  sb_append(out, "      }\n");
  sb_append(out, "      var canvas=w.querySelector('.map-canvas');\n");
  sb_append(out, "      if(window.L) renderLeafletMap(canvas,geo);\n");
  sb_append(out, "      else {clearNode(canvas);canvas.appendChild(drawGeometries(extractGeoGeometries(geo)));}\n");
  sb_append(out, "    }catch(err){diagramError(w,title,err);}\n");
  sb_append(out, "  });\n");
  sb_append(out, "}\n");
  sb_append(out, "function parseAsciiStlTriangles(src){\n");
  sb_append(out, "  var pending=[],triangles=[];\n");
  sb_append(out, "  String(src||'').split(/\\r?\\n/).forEach(function(line){\n");
  sb_append(out, "    var match=line.trim().match(/^vertex\\s+([-+]?\\d*\\.?\\d+(?:e[-+]?\\d+)?)\\s+([-+]?\\d*\\.?\\d+(?:e[-+]?\\d+)?)\\s+([-+]?\\d*\\.?\\d+(?:e[-+]?\\d+)?)/i);\n");
  sb_append(out, "    if(!match) return;\n");
  sb_append(out, "    pending.push([Number(match[1]),Number(match[2]),Number(match[3])]);\n");
  sb_append(out, "    if(pending.length===3) triangles.push(pending.splice(0,3));\n");
  sb_append(out, "  });\n");
  sb_append(out, "  if(!triangles.length) throw new Error('No ASCII STL triangles found.');\n");
  sb_append(out, "  return triangles;\n");
  sb_append(out, "}\n");
  sb_append(out, "function createStlCanvasViewer(canvas,triangles){\n");
  sb_append(out, "  var points=[]; triangles.forEach(function(t){points=points.concat(t);});\n");
  sb_append(out, "  var center=[0,1,2].map(function(axis){return points.reduce(function(sum,p){return sum+p[axis];},0)/points.length;});\n");
  sb_append(out, "  var radius=Math.max.apply(null,points.map(function(p){return Math.hypot(p[0]-center[0],p[1]-center[1],p[2]-center[2]);}));\n");
  sb_append(out, "  if(!isFinite(radius)||radius<=0) radius=1;\n");
  sb_append(out, "  var state={rx:-0.7,ry:0.55,dragging:false,x:0,y:0};\n");
  sb_append(out, "  function rotate(point){\n");
  sb_append(out, "    var x=(point[0]-center[0])/radius,y=(point[1]-center[1])/radius,z=(point[2]-center[2])/radius;\n");
  sb_append(out, "    var cy=Math.cos(state.ry),sy=Math.sin(state.ry),cx=Math.cos(state.rx),sx=Math.sin(state.rx);\n");
  sb_append(out, "    var x1=x*cy+z*sy,z1=-x*sy+z*cy,y1=y;\n");
  sb_append(out, "    var y2=y1*cx-z1*sx,z2=y1*sx+z1*cx;\n");
  sb_append(out, "    return [x1,y2,z2];\n");
  sb_append(out, "  }\n");
  sb_append(out, "  function draw(){\n");
  sb_append(out, "    var dpr=window.devicePixelRatio||1,w=canvas.clientWidth||640,h=canvas.clientHeight||360;\n");
  sb_append(out, "    canvas.width=Math.max(1,Math.floor(w*dpr)); canvas.height=Math.max(1,Math.floor(h*dpr));\n");
  sb_append(out, "    var ctx=canvas.getContext('2d'); ctx.setTransform(dpr,0,0,dpr,0,0); ctx.clearRect(0,0,w,h);\n");
  sb_append(out, "    var scale=Math.min(w,h)*0.38;\n");
  sb_append(out, "    var tris=triangles.map(function(t){var pts=t.map(rotate);return{pts:pts,z:(pts[0][2]+pts[1][2]+pts[2][2])/3,normal:triangleNormal(pts)};}).sort(function(a,b){return a.z-b.z;});\n");
  sb_append(out, "    tris.forEach(function(tri){\n");
  sb_append(out, "      ctx.beginPath(); ctx.moveTo(w/2+tri.pts[0][0]*scale,h/2-tri.pts[0][1]*scale);\n");
  sb_append(out, "      ctx.lineTo(w/2+tri.pts[1][0]*scale,h/2-tri.pts[1][1]*scale); ctx.lineTo(w/2+tri.pts[2][0]*scale,h/2-tri.pts[2][1]*scale); ctx.closePath();\n");
  sb_append(out, "      var shade=Math.max(0.08,Math.min(0.42,0.16+Math.abs(tri.normal[2])*0.26));\n");
  sb_append(out, "      ctx.globalAlpha=shade; ctx.fillStyle='#8c959f'; ctx.fill(); ctx.globalAlpha=0.58; ctx.strokeStyle='#57606a'; ctx.lineWidth=1; ctx.stroke(); ctx.globalAlpha=1;\n");
  sb_append(out, "    });\n");
  sb_append(out, "  }\n");
  sb_append(out, "  canvas.addEventListener('pointerdown',function(e){state.dragging=true;state.x=e.clientX;state.y=e.clientY;if(canvas.setPointerCapture)canvas.setPointerCapture(e.pointerId);});\n");
  sb_append(out, "  canvas.addEventListener('pointermove',function(e){if(!state.dragging)return;state.ry+=(e.clientX-state.x)*0.01;state.rx+=(e.clientY-state.y)*0.01;state.x=e.clientX;state.y=e.clientY;draw();});\n");
  sb_append(out, "  ['pointerup','pointercancel','pointerleave'].forEach(function(type){canvas.addEventListener(type,function(){state.dragging=false;});});\n");
  sb_append(out, "  if(window.ResizeObserver) new ResizeObserver(draw).observe(canvas); else window.addEventListener('resize',draw);\n");
  sb_append(out, "  requestAnimationFrame(draw); draw();\n");
  sb_append(out, "}\n");
  sb_append(out, "function triangleNormal(tri){\n");
  sb_append(out, "  var a=tri[0],b=tri[1],c=tri[2];\n");
  sb_append(out, "  var ux=b[0]-a[0],uy=b[1]-a[1],uz=b[2]-a[2];\n");
  sb_append(out, "  var vx=c[0]-a[0],vy=c[1]-a[1],vz=c[2]-a[2];\n");
  sb_append(out, "  var nx=uy*vz-uz*vy,ny=uz*vx-ux*vz,nz=ux*vy-uy*vx;\n");
  sb_append(out, "  var len=Math.hypot(nx,ny,nz)||1;\n");
  sb_append(out, "  return [nx/len,ny/len,nz/len];\n");
  sb_append(out, "}\n");
  sb_append(out, "function renderStl(){\n");
  sb_append(out, "  document.querySelectorAll('.diagramShell[data-ghmd-diagram=\"stl\"]').forEach(function(shell){\n");
  sb_append(out, "    try{\n");
  sb_append(out, "      var canvas=shell.querySelector('canvas.stlCanvas');\n");
  sb_append(out, "      createStlCanvasViewer(canvas,parseAsciiStlTriangles(decodeB64(shell.getAttribute('data-ghmd-source'))));\n");
  sb_append(out, "    }catch(err){diagramError(shell,'STL',err);}\n");
  sb_append(out, "  });\n");
  sb_append(out, "}\n");
  sb_append(out, "function boot(){highlightCode();renderMermaid();renderMaps();renderStl();typesetMath();}\n");
  sb_append(out, "if(document.readyState==='loading') document.addEventListener('DOMContentLoaded',boot); else boot();\n");
  sb_append(out, "})();\n");
  sb_append(out, "</script>\n");
  sb_append(out, "</body>\n");
  sb_append(out, "</html>\n");
}

static char *markdown_to_html_document(const char *markdown) {
  Lines lines = split_lines(markdown);
  RenderCtx ctx;
  slugmap_init(&ctx.headings);
  StrBuf out;
  sb_init(&out);
  append_document_prefix(&out);
  render_blocks(&out, lines.v, 0, lines.n, &ctx);
  append_document_suffix(&out);
  char *result = xstrdup_local(sb_cstr(&out));
  sb_free(&out);
  slugmap_free(&ctx.headings);
  free_lines(&lines);
  return result;
}

SEXP C_ghmd2html_convert(SEXP markdown_) {
  if (!Rf_isString(markdown_) || XLENGTH(markdown_) != 1) {
    Rf_error("markdown must be a length-one character string");
  }
  if (STRING_ELT(markdown_, 0) == NA_STRING) {
    Rf_error("markdown must not be NA");
  }
  const char *markdown = CHAR(STRING_ELT(markdown_, 0));
  char *html = markdown_to_html_document(markdown);
  SEXP ans = PROTECT(Rf_allocVector(STRSXP, 1));
  SET_STRING_ELT(ans, 0, Rf_mkCharCE(html, CE_UTF8));
  free(html);
  UNPROTECT(1);
  return ans;
}

static const R_CallMethodDef callMethods[] = {
  {"C_ghmd2html_convert", (DL_FUNC)&C_ghmd2html_convert, 1},
  {NULL, NULL, 0}
};

void R_init_ghmd2html(DllInfo *dll) {
  R_registerRoutines(dll, NULL, callMethods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
