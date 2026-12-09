/* The probability of a CUDD BDD, for probalog's CUDD backend: one walk over
 * the diagram in C, each regular node's probability and its negation's
 * kept apart so that neither is one minus the other. The memo lives across
 * counts, keyed by node, and is cleared before each garbage collection,
 * after which a freed node's address may name another node. Variable i
 * holds with probability weights[i], appended as variables are made. */
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include "cudd.h"

typedef struct { DdNode *key; double v, nv; } slot;

static DdManager *owner = NULL;
static slot *tab = NULL;
static size_t cap = 0, used = 0;
static double *weights = NULL;
static size_t nweights = 0, wcap = 0;

static size_t hash(DdNode *p) {
  uint64_t x = (uint64_t)(uintptr_t)p;
  x ^= x >> 33; x *= 0xff51afd7ed558ccdULL; x ^= x >> 33;
  return (size_t)(x & (cap - 1));
}

static void clear(void) {
  if (tab) for (size_t i = 0; i < cap; i++) tab[i].key = NULL;
  used = 0;
}

static int before_gc(DdManager *dd, const char *s, void *data) {
  (void)dd; (void)s; (void)data;
  clear();
  return 1;
}

static void grow(void) {
  size_t ocap = cap; slot *old = tab;
  cap = cap ? cap * 2 : 1 << 16;
  tab = calloc(cap, sizeof(slot));
  used = 0;
  for (size_t i = 0; i < ocap; i++)
    if (old[i].key) {
      size_t h = hash(old[i].key);
      while (tab[h].key) h = (h + 1) & (cap - 1);
      tab[h] = old[i]; used++;
    }
  free(old);
}

/* A new manager starts an empty memo and weight table, and the hook. */
void probalog_cudd_start(DdManager *dd) {
  owner = dd;
  clear();
  nweights = 0;
  Cudd_AddHook(dd, before_gc, CUDD_PRE_GC_HOOK);
}

void probalog_cudd_weight(double p) {
  if (nweights == wcap) {
    wcap = wcap ? wcap * 2 : 1024;
    weights = realloc(weights, wcap * sizeof(double));
  }
  weights[nweights++] = p;
}

static void value(DdNode *r, double *v, double *nv) {
  if (Cudd_IsConstant(r)) { *v = 1.0; *nv = 0.0; return; }
  if (2 * (used + 1) > cap) grow();
  size_t h = hash(r);
  while (tab[h].key) {
    if (tab[h].key == r) { *v = tab[h].v; *nv = tab[h].nv; return; }
    h = (h + 1) & (cap - 1);
  }
  double w = weights[Cudd_NodeReadIndex(r)];
  double t, nt, e, ne;
  DdNode *T = Cudd_T(r), *E = Cudd_E(r);
  value(Cudd_Regular(T), &t, &nt);
  if (Cudd_IsComplement(T)) { double x = t; t = nt; nt = x; }
  value(Cudd_Regular(E), &e, &ne);
  if (Cudd_IsComplement(E)) { double x = e; e = ne; ne = x; }
  *v = w * t + (1.0 - w) * e;
  *nv = w * nt + (1.0 - w) * ne;
  /* the children's inserts may have grown the table */
  h = hash(r);
  while (tab[h].key) h = (h + 1) & (cap - 1);
  tab[h].key = r; tab[h].v = *v; tab[h].nv = *nv; used++;
}

double probalog_cudd_prob(DdManager *dd, DdNode *f) {
  if (dd != owner) probalog_cudd_start(dd);
  double v, nv;
  value(Cudd_Regular(f), &v, &nv);
  return Cudd_IsComplement(f) ? nv : v;
}
