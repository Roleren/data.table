/* Experimental long-input, short-output path. Row offsets are R_xlen_t;
 * output group IDs alone are int32. Never pass a long intermediate to the
 * ordinary data.table indexing/grouping machinery. */
#include "data.table.h"
#include <stdlib.h>
#include <string.h>
#include <math.h>
#ifdef _OPENMP
#include <omp.h>
#endif

static void long_error(const char *message) {
  error("data.table long input: %s", message);
}

SEXP long_index_bits(void) {
  return ScalarInteger(R_XLEN_T_MAX>INT_MAX ? 64 : 32);
}

SEXP long_set(SEXP x, SEXP j, SEXP value) {
  if (TYPEOF(x)!=VECSXP || TYPEOF(j)!=STRSXP || XLENGTH(j)!=1)
    long_error("set() requires one existing column name and one vector value");
  SEXP names=getAttrib(x,R_NamesSymbol);
  if (TYPEOF(names)!=STRSXP) long_error("long table has invalid column names");
  int col=-1;
  for (R_xlen_t k=0; k<XLENGTH(names); k++)
    if (STRING_ELT(names,k)==STRING_ELT(j,0) ||
        !strcmp(CHAR(STRING_ELT(names,k)),CHAR(STRING_ELT(j,0)))) { col=(int)k; break; }
  if (col<0) long_error("set() can only replace an existing long-table column");
  SEXP old=VECTOR_ELT(x,col);
  if (XLENGTH(value)!=XLENGTH(old) || !isVector(value))
    long_error("set() replacement must have the same long length as the column");
  int st=TYPEOF(old), vt=TYPEOF(value);
  if (!((st==vt) || (st==REALSXP && (vt==INTSXP || vt==LGLSXP)) ||
        (vt==REALSXP && (st==INTSXP || st==LGLSXP))))
    long_error("set() replacement has an incompatible column type");
  SET_VECTOR_ELT(x,col,value);
  return x;
}

SEXP long_reorder(SEXP x, SEXP o) {
  if (TYPEOF(x)!=VECSXP || TYPEOF(o)!=INTSXP) long_error("long reorder requires a table and integer order");
  R_xlen_t n=XLENGTH(x) ? XLENGTH(VECTOR_ELT(x,0)) : 0;
  if (XLENGTH(o)!=n) long_error("long reorder order has the wrong length");
  for (R_xlen_t k=0; k<n; k++) if (INTEGER_ELT(o,k)<1 || (R_xlen_t)INTEGER_ELT(o,k)>n)
    long_error("long reorder order is out of range");
  for (R_xlen_t j=0; j<XLENGTH(x); j++) {
    SEXP src=VECTOR_ELT(x,j), dst=PROTECT(allocVector(TYPEOF(src),n));
    copyMostAttrib(src,dst); setAttrib(dst,R_NamesSymbol,R_NilValue);
    for (R_xlen_t k=0; k<n; k++) {
      R_xlen_t at=(R_xlen_t)INTEGER_ELT(o,k)-1;
      switch(TYPEOF(src)) {
      case INTSXP: INTEGER(dst)[k]=INTEGER_ELT(src,at); break;
      case LGLSXP: LOGICAL(dst)[k]=LOGICAL_ELT(src,at); break;
      case REALSXP: REAL(dst)[k]=REAL_ELT(src,at); break;
      case STRSXP: SET_STRING_ELT(dst,k,STRING_ELT(src,at)); break;
      default: UNPROTECT(1); long_error("unsupported long reorder column type");
      }
    }
    SET_VECTOR_ELT(x,j,dst); UNPROTECT(1);
  }
  return x;
}

static R_xlen_t long_rows(SEXP x) {
  if (TYPEOF(x)!=VECSXP) long_error("expected a list of columns");
  if (XLENGTH(x)>INT_MAX) long_error("too many columns");
  R_xlen_t n=0;
  for (R_xlen_t j=0; j<XLENGTH(x); j++) {
    SEXP col=VECTOR_ELT(x,j);
    if (!isVector(col)) long_error("columns must be vectors");
    R_xlen_t m=XLENGTH(col);
    if (!j) n=m;
    else if (m!=n) long_error("columns have unequal lengths; recycling is not supported");
  }
  return n;
}

SEXP long_nrow(SEXP x) {
  R_xlen_t n = long_rows(x);
  return n<=INT_MAX ? ScalarInteger((int)n) : ScalarReal((double)n);
}

SEXP long_needed(SEXP l) {
  if (TYPEOF(l)!=VECSXP) long_error("expected a list of tables");
  R_xlen_t total = 0;
  for (R_xlen_t i=0; i<XLENGTH(l); i++) {
    SEXP x = VECTOR_ELT(l,i);
    if (isNull(x)) continue;
    if (TYPEOF(x)!=VECSXP) return ScalarLogical(FALSE); // legacy validation
    R_xlen_t n = 0;
    for (R_xlen_t j=0; j<XLENGTH(x); j++) {
      SEXP col=VECTOR_ELT(x,j);
      if (isNull(col)) continue;
      if (!isVector(col)) return ScalarLogical(FALSE);
      R_xlen_t m = XLENGTH(col);
      if (m>n) n=m;
    }
    if (n>INT_MAX || total>INT_MAX-n) return ScalarLogical(TRUE);
    total += n;
  }
  return ScalarLogical(FALSE);
}

static int integer_elt(SEXP x, R_xlen_t i) {
  return TYPEOF(x)==LGLSXP ? LOGICAL_ELT(x,i) : INTEGER_ELT(x,i);
}

// Copy into the final destination in bounded regions. The destination itself
// doubles as the remapping buffer: no extra long vector or forced ALTREP
// materialization. Identity mappings need validation but no remapping at all.
static void long_bind_factor(SEXP src, SEXP target, R_xlen_t offset, SEXP map) {
  R_xlen_t n=XLENGTH(src);
  unsigned int levels=(unsigned int)XLENGTH(map);
  const int *mapping=INTEGER(map);
  bool identity=true;
  for (unsigned int k=0; k<levels; k++) {
    if (!(k & 65535)) R_CheckUserInterrupt();
    if (mapping[k]!=(int)(k+1)) { identity=false; break; }
  }
  int *out=INTEGER(target)+offset;
  const int *src_ptr=(const int *)DATAPTR_OR_NULL(src);
  if (src_ptr && identity) {
    // Ordinary factors are contiguous. One memcpy avoids hundreds of
    // million INTEGER_ELT calls; ALTREP factors use the block fallback below.
    if (n > SIZE_MAX/sizeof(int)) long_error("factor copy size overflow");
    memcpy(out,src_ptr,n*sizeof(int));
    for (R_xlen_t i=0; i<n;) {
      R_xlen_t count=n-i < 1048576 ? n-i : 1048576;
      unsigned int invalid=0;
#if defined(_OPENMP) && _OPENMP >= 201307
      #pragma omp simd reduction(|:invalid)
#endif
      for (R_xlen_t k=0; k<count; k++) {
        int v=out[i+k]; invalid |= (v!=NA_INTEGER) & ((unsigned int)v-1U >= levels);
      }
      if (invalid) long_error("factor code out of range");
      i+=count;
    }
    return;
  }
  for (R_xlen_t i=0; i<n;) {
    R_CheckUserInterrupt();
    R_xlen_t count=n-i < 1048576 ? n-i : 1048576;
    R_xlen_t copied=INTEGER_GET_REGION(src,i,count,out+i);
    if (copied<1 || copied>count) long_error("factor vector returned an invalid region length");
    // A reduction, not an early-exit branch or per-element R API call: this
    // permits SIMD validation. Unsigned subtraction avoids NA/INT_MIN overflow.
    unsigned int invalid=0;
#if defined(_OPENMP) && _OPENMP >= 201307
    #pragma omp simd reduction(|:invalid)
#endif
    for (R_xlen_t k=0; k<copied; k++) {
      int v=out[i+k];
      invalid |= (v!=NA_INTEGER) & ((unsigned int)v-1U >= levels);
    }
    if (invalid) long_error("factor code out of range");
    if (!identity) {
      for (R_xlen_t k=0; k<copied; k++) {
        int v=out[i+k];
        if (v!=NA_INTEGER) out[i+k]=mapping[v-1];
      }
    }
    i+=copied;
  }
}

SEXP long_bind(SEXP l, SEXP prototypes, SEXP maps) {
  if (TYPEOF(l)!=VECSXP || TYPEOF(prototypes)!=VECSXP || TYPEOF(maps)!=VECSXP || XLENGTH(maps)!=XLENGTH(l))
    long_error("invalid binder metadata");
  if (XLENGTH(prototypes)>INT_MAX) long_error("too many columns");
  int nc = (int)XLENGTH(prototypes);
  R_xlen_t total=0;
  for (R_xlen_t i=0; i<XLENGTH(l); i++) {
    SEXP x=VECTOR_ELT(l,i), map=VECTOR_ELT(maps,i);
    if (TYPEOF(x)!=VECSXP || XLENGTH(x)!=nc || TYPEOF(map)!=VECSXP || XLENGTH(map)!=nc)
      long_error("inconsistent binder schema");
    R_xlen_t n=long_rows(x);
    if (n>R_XLEN_T_MAX-total) long_error("combined row count exceeds R's vector length limit");
    total+=n;
    for (int j=0; j<nc; j++) {
      SEXP src=VECTOR_ELT(x,j), proto=VECTOR_ELT(prototypes,j), m=VECTOR_ELT(map,j);
      int st=TYPEOF(src), tt=TYPEOF(proto);
      bool factor=inherits(src,"factor");
      if (tt!=INTSXP && tt!=LGLSXP && tt!=REALSXP && tt!=STRSXP) long_error("unsupported output column type");
      if (factor) {
        SEXP lev=getAttrib(src,R_LevelsSymbol);
        if (st!=INTSXP || TYPEOF(lev)!=STRSXP || XLENGTH(lev)>INT_MAX) long_error("invalid factor");
        if (tt==INTSXP) {
          if (TYPEOF(m)!=INTSXP || XLENGTH(m)!=XLENGTH(lev)) long_error("invalid factor mapping");
          R_xlen_t target_levels=XLENGTH(getAttrib(proto,R_LevelsSymbol));
          for (R_xlen_t k=0; k<XLENGTH(m); k++)
            if (INTEGER(m)[k]<1 || INTEGER(m)[k]>target_levels) long_error("factor mapping out of range");
        } else if (tt!=STRSXP) long_error("incompatible factor output type");
      } else if (!(st==tt || (tt==REALSXP && (st==INTSXP || st==LGLSXP)) || (tt==INTSXP && st==LGLSXP))) {
        long_error("incompatible input column type");
      }
    }
  }
  SEXP ans=PROTECT(allocVector(VECSXP,nc));
  for (int j=0; j<nc; j++) {
    SEXP proto=VECTOR_ELT(prototypes,j);
    SET_VECTOR_ELT(ans,j,allocVector(TYPEOF(proto),total));
    SEXP target=VECTOR_ELT(ans,j);
    copyMostAttrib(proto,target);
    R_xlen_t offset=0;
    for (R_xlen_t t=0; t<XLENGTH(l); t++) {
      SEXP src=VECTOR_ELT(VECTOR_ELT(l,t),j);
      R_xlen_t n=XLENGTH(src);
      bool factor=inherits(src,"factor");
      SEXP lev=factor ? getAttrib(src,R_LevelsSymbol) : R_NilValue;
      SEXP map=VECTOR_ELT(VECTOR_ELT(maps,t),j);
      if (factor && TYPEOF(target)==INTSXP) {
        long_bind_factor(src,target,offset,map);
        offset+=n;
        continue;
      }
      // GET_REGION supports ALTREP inputs without materializing a second full
      // vector. Bounded copies also remain interruptible for billion-row input.
      if (!factor && TYPEOF(src)==TYPEOF(target) && TYPEOF(target)!=STRSXP) {
        const void *src_ptr=DATAPTR_OR_NULL(src);
        if (src_ptr) {
          size_t bytes=(size_t)n*(TYPEOF(target)==REALSXP ? sizeof(double) : sizeof(int));
          if (n && bytes/n != (TYPEOF(target)==REALSXP ? sizeof(double) : sizeof(int))) long_error("column copy size overflow");
          void *dst = TYPEOF(target)==REALSXP ? (void *)(REAL(target)+offset) :
                      TYPEOF(target)==LGLSXP ? (void *)(LOGICAL(target)+offset) :
                      (void *)(INTEGER(target)+offset);
          memcpy(dst,src_ptr,bytes);
          offset+=n;
          continue;
        }
        for (R_xlen_t i=0; i<n;) {
          R_CheckUserInterrupt();
          R_xlen_t count=n-i < 1048576 ? n-i : 1048576, copied=0;
          switch (TYPEOF(target)) {
          case INTSXP: copied=INTEGER_GET_REGION(src,i,count,INTEGER(target)+offset+i); break;
          case LGLSXP: copied=LOGICAL_GET_REGION(src,i,count,LOGICAL(target)+offset+i); break;
          case REALSXP: copied=REAL_GET_REGION(src,i,count,REAL(target)+offset+i); break;
          }
          if (copied<1 || copied>count) long_error("input vector returned an invalid region length");
          i+=copied;
        }
        offset+=n;
        continue;
      }
      for (R_xlen_t i=0; i<n; i++) {
        if (!(i & 65535)) R_CheckUserInterrupt();
        R_xlen_t at=offset+i;
        if (factor) {
          int v=INTEGER_ELT(src,i);
          if (v!=NA_INTEGER && (v<1 || v>XLENGTH(lev))) long_error("factor code out of range");
          if (TYPEOF(target)==INTSXP) INTEGER(target)[at]=v==NA_INTEGER ? NA_INTEGER : INTEGER(map)[v-1];
          else SET_STRING_ELT(target,at,v==NA_INTEGER ? NA_STRING : STRING_ELT(lev,v-1));
        } else switch(TYPEOF(target)) {
        case LGLSXP: LOGICAL(target)[at]=LOGICAL_ELT(src,i); break;
        case INTSXP: INTEGER(target)[at]=integer_elt(src,i); break;
        case REALSXP:
          if (TYPEOF(src)==REALSXP) REAL(target)[at]=REAL_ELT(src,i);
          else { int v=integer_elt(src,i); REAL(target)[at]=v==NA_INTEGER ? NA_REAL : v; }
          break;
        case STRSXP: SET_STRING_ELT(target,at,STRING_ELT(src,i)); break;
        }
      }
      offset+=n;
    }
  }
  setAttrib(ans,R_NamesSymbol,getAttrib(prototypes,R_NamesSymbol));
  UNPROTECT(1);
  return ans;
}

typedef struct {
  R_xlen_t row;
  uint64_t hash;
  long double sum;
  unsigned char missing; // 0=none, 1=NaN, 2=NA
} long_group;

typedef struct {
  SEXP x, by, value, current;
  int nk, max_groups;
  bool narm;
  R_xlen_t n;
  size_t ng, capacity, slots;
  long_group *groups;
  uint32_t *table, *pending_table;
  SEXP *keys;
  const int **key_ptr;
  const SEXP **string_ptr;
  SEXP *current_string;
  int *key_type;
  int *factor_gid;
  int factor_nlevels;
  bool factor_fast;
} long_ctx;

static void long_cleanup(void *data, Rboolean jump) {
  long_ctx *c=(long_ctx *)data;
  free(c->groups); c->groups=NULL;
  free(c->table); c->table=NULL;
  free(c->pending_table); c->pending_table=NULL;
  free(c->factor_gid); c->factor_gid=NULL;
}

static uint64_t mix64(uint64_t x) {
  x ^= x>>30; x *= UINT64_C(0xbf58476d1ce4e5b9);
  x ^= x>>27; x *= UINT64_C(0x94d049bb133111eb);
  return x ^ (x>>31);
}

static const char *long_text(SEXP s) {
  if (getCharCE(s)==CE_BYTES && !IS_ASCII(s)) long_error("bytes-encoded non-ASCII keys are unsupported");
  return IS_ASCII(s) || IS_UTF8(s) ? CHAR(s) : translateCharUTF8(s);
}

static uint64_t text_hash(SEXP s) {
  if (s==NA_STRING) return UINT64_C(0xfad7e320905bc863);
  void *watermark=vmaxget();
  const unsigned char *p=(const unsigned char *)long_text(s);
  uint64_t h=UINT64_C(14695981039346656037);
  while (*p) { h^=*p++; h*=UINT64_C(1099511628211); }
  vmaxset(watermark);
  return mix64(h);
}

static bool same_group(long_ctx *c, R_xlen_t row, const int *current_int) {
  for (int j=0; j<c->nk; j++) {
    SEXP col=c->keys[j];
    if (c->key_type[j]==STRSXP) {
      SEXP a=c->current_string[j];
      SEXP b=c->string_ptr[j] ? c->string_ptr[j][row] : PROTECT(STRING_ELT(col,row));
      bool same=a==b;
      if (!same && a!=NA_STRING && b!=NA_STRING) {
        void *watermark=vmaxget();
        same=!strcmp(long_text(a),long_text(b));
        vmaxset(watermark);
      }
      if (!c->string_ptr[j]) UNPROTECT(1);
      if (!same) return false;
    } else if ((c->key_ptr[j] ? c->key_ptr[j][row] : integer_elt(col,row))!=current_int[j]) return false;
  }
  return true;
}

static void long_grow(long_ctx *c) {
  if (c->ng >= (size_t)c->max_groups) long_error("distinct groups exceed max.groups; use filtering or partitioned output");
  size_t cap=c->capacity ? c->capacity*2 : 1024;
  if (cap>(size_t)c->max_groups) cap=c->max_groups;
  if (cap>SIZE_MAX/sizeof(long_group)) long_error("group allocation size overflow");
  long_group *groups=realloc(c->groups,cap*sizeof(long_group));
  if (!groups) long_error("cannot allocate group accumulators; reduce input/output size");
  c->groups=groups; c->capacity=cap;
}

static void long_rehash(long_ctx *c) {
  size_t n=c->slots ? c->slots*2 : 2048;
  if (n<c->slots || n>SIZE_MAX/sizeof(uint32_t)) long_error("hash allocation size overflow");
  uint32_t *table=calloc(n,sizeof(uint32_t));
  if (!table) long_error("cannot allocate grouping hash table; reduce input/output size");
  c->pending_table=table; // owned by unwind cleanup while rehashing
  for (size_t g=0; g<c->ng; g++) {
    if (!(g & 65535)) R_CheckUserInterrupt();
    size_t at=c->groups[g].hash & (n-1);
    while (table[at]) at=(at+1)&(n-1);
    table[at]=(uint32_t)(g+1);
  }
  free(c->table); c->table=table; c->slots=n;
  c->pending_table=NULL;
}

static void long_factor_parallel_sum(long_ctx *c, const int *key_data,
                                     const int *score_int, const double *score_real) {
  // Discover first-observed group order once; then use independent per-thread
  // accumulators so common three-level factors do not serialize on atomics.
  for (R_xlen_t i=0; i<c->n; i++) {
    if (!(i & 65535)) R_CheckUserInterrupt();
    int code=key_data[i];
    if (code!=NA_INTEGER && (code<1 || code>c->factor_nlevels)) long_error("grouping factor code out of range");
    int slot=code==NA_INTEGER ? c->factor_nlevels : code-1;
    if (slot<0 || slot>c->factor_nlevels) long_error("grouping factor code out of range");
    if (c->factor_gid[slot]<0) {
      if (c->ng==c->capacity) long_grow(c);
      c->factor_gid[slot]=(int)c->ng;
      c->groups[c->ng++]=(long_group){.row=i,.hash=0,.sum=0,.missing=0};
    }
  }
#ifdef _OPENMP
  int nt=getDTthreads(c->n, false);
#else
  int nt=1;
#endif
  size_t ng=c->ng;
  if (ng > SIZE_MAX/(size_t)nt/sizeof(long double)) long_error("factor accumulator size overflow");
  long double *partial=calloc((size_t)nt*ng,sizeof(long double));
  unsigned char *missing=calloc((size_t)nt*ng,sizeof(unsigned char));
  if (!partial || !missing) { free(partial); free(missing); long_error("cannot allocate factor accumulators"); }
#ifdef _OPENMP
  #pragma omp parallel num_threads(nt)
  {
    int me=omp_get_thread_num();
    #pragma omp for schedule(static)
    for (R_xlen_t i=0; i<c->n; i++) {
      int code=key_data[i];
      int slot=code==NA_INTEGER ? c->factor_nlevels : code-1;
      size_t g=(size_t)c->factor_gid[slot];
      double value=score_real ? score_real[i] : (score_int[i]==NA_INTEGER ? NA_REAL : score_int[i]);
      if (ISNAN(value)) {
        if (!c->narm) { unsigned char kind=R_IsNA(value) ? 2 : 1; if (kind>missing[(size_t)me*ng+g]) missing[(size_t)me*ng+g]=kind; }
      } else partial[(size_t)me*ng+g]+=(long double)value;
    }
  }
#else
  for (R_xlen_t i=0; i<c->n; i++) {
    int code=key_data[i];
    size_t g=(size_t)c->factor_gid[code==NA_INTEGER ? c->factor_nlevels : code-1];
    double value=score_real ? score_real[i] : (score_int[i]==NA_INTEGER ? NA_REAL : score_int[i]);
    if (ISNAN(value)) { if (!c->narm) { unsigned char kind=R_IsNA(value)?2:1; if (kind>missing[g]) missing[g]=kind; } }
    else partial[g]+=(long double)value;
  }
#endif
  for (size_t g=0; g<ng; g++) {
    for (int me=0; me<nt; me++) {
      c->groups[g].sum+=partial[(size_t)me*ng+g];
      if (missing[(size_t)me*ng+g]>c->groups[g].missing) c->groups[g].missing=missing[(size_t)me*ng+g];
    }
  }
  free(partial); free(missing);
}

static SEXP long_sum_body(void *data) {
  long_ctx *c=(long_ctx *)data;
  c->current=PROTECT(allocVector(VECSXP,c->nk));
  int *current_int=(int *)R_alloc(c->nk,sizeof(int));
  // Cache the last string hash per key column: chromosome/CIGAR often repeat.
  SEXP last=PROTECT(allocVector(VECSXP,c->nk));
  uint64_t *last_hash=(uint64_t *)R_alloc(c->nk,sizeof(uint64_t));
  c->keys=(SEXP *)R_alloc(c->nk,sizeof(SEXP));
  c->key_ptr=(const int **)R_alloc(c->nk,sizeof(int *));
  c->string_ptr=(const SEXP **)R_alloc(c->nk,sizeof(SEXP *));
  c->current_string=(SEXP *)R_alloc(c->nk,sizeof(SEXP));
  c->key_type=(int *)R_alloc(c->nk,sizeof(int));
  // Bounded direct-mapped cache shared across materialized character keys.
  // Those CHARSXPs remain rooted by x. ALTREP strings use protected `last`.
  enum { STRING_CACHE_SIZE=4096 };
  SEXP *string_cache=(SEXP *)R_alloc(STRING_CACHE_SIZE,sizeof(SEXP));
  uint64_t *hash_cache=(uint64_t *)R_alloc(STRING_CACHE_SIZE,sizeof(uint64_t));
  memset(string_cache,0,STRING_CACHE_SIZE*sizeof(SEXP));
  int *factor_levels=(int *)R_alloc(c->nk,sizeof(int));
  for (int j=0; j<c->nk; j++) {
    SEXP col=c->keys[j]=VECTOR_ELT(c->x,INTEGER(c->by)[j]-1);
    c->key_type[j]=TYPEOF(col);
    c->string_ptr[j]=TYPEOF(col)==STRSXP ? (const SEXP *)DATAPTR_OR_NULL(col) : NULL;
    c->key_ptr[j]=TYPEOF(col)==STRSXP ? NULL : (const int *)DATAPTR_OR_NULL(col);
    factor_levels[j]=inherits(col,"factor") ? (int)XLENGTH(getAttrib(col,R_LevelsSymbol)) : -1;
  }
  // A small single factor is already a dense integer key. A direct code map
  // removes hash/probe/equality work while retaining first-observed ordering.
  if (c->factor_fast) {
    c->factor_gid=malloc(((size_t)c->factor_nlevels+1)*sizeof(int));
    if (!c->factor_gid) long_error("cannot allocate factor grouping map; reduce factor levels");
    for (int j=0; j<=c->factor_nlevels; j++) c->factor_gid[j]=-1;
  }
  const int *score_int=TYPEOF(c->value)==REALSXP ? NULL : (const int *)DATAPTR_OR_NULL(c->value);
  const double *score_real=TYPEOF(c->value)==REALSXP ? (const double *)DATAPTR_OR_NULL(c->value) : NULL;
  const bool score_is_real=TYPEOF(c->value)==REALSXP;
  bool factor_parallel = c->factor_fast && c->n >= 10000000 && c->key_ptr[0] && (score_int || score_real);
  if (factor_parallel) {
    long_factor_parallel_sum(c,c->key_ptr[0],score_int,score_real);
  } else if (!c->factor_fast) long_rehash(c);
  if (factor_parallel) goto build_output;
  for (R_xlen_t i=0; i<c->n; i++) {
    if (!(i & 65535)) R_CheckUserInterrupt();
    uint64_t h=UINT64_C(0x8d24c771e9036a5b);
    size_t g=0;
    for (int j=0; j<c->nk; j++) {
      SEXP col=c->keys[j];
      uint64_t v;
      if (c->key_type[j]==STRSXP) {
        if (c->string_ptr[j]) {
          SEXP s=c->current_string[j]=c->string_ptr[j][i];
          size_t slot=((uintptr_t)s>>4)&(STRING_CACHE_SIZE-1);
          if (string_cache[slot]==s) v=hash_cache[slot];
          else { v=text_hash(s); string_cache[slot]=s; hash_cache[slot]=v; }
        } else {
          SET_VECTOR_ELT(c->current,j,STRING_ELT(col,i));
          SEXP s=c->current_string[j]=VECTOR_ELT(c->current,j);
          if (s==VECTOR_ELT(last,j)) v=last_hash[j];
          else { v=text_hash(s); SET_VECTOR_ELT(last,j,s); last_hash[j]=v; }
        }
      } else {
        int x=c->key_ptr[j] ? c->key_ptr[j][i] : integer_elt(col,i);
        if (factor_levels[j]>=0 && x!=NA_INTEGER &&
            (x<1 || x>factor_levels[j])) long_error("grouping factor code out of range");
        current_int[j]=x;
        // The ordered combination below already avalanches each key; hashing
        // an integer twice adds work without improving equality semantics.
        v=(uint32_t)x;
      }
      h=mix64(h ^ v ^ (uint64_t)j);
    }
    if (c->factor_fast) {
      int code=current_int[0];
      int slot=code==NA_INTEGER ? c->factor_nlevels : code-1;
      if (slot<0 || slot>c->factor_nlevels) long_error("grouping factor code out of range");
      if (c->factor_gid[slot]<0) {
        if (c->ng==c->capacity) long_grow(c);
        g=c->ng++;
        c->factor_gid[slot]=(int)g;
        c->groups[g]=(long_group){.row=i,.hash=0,.sum=0,.missing=0};
      } else g=(size_t)c->factor_gid[slot];
    } else {
      if (c->ng >= c->slots/2) long_rehash(c);
      size_t at=h & (c->slots-1);
      while (c->table[at]) {
        g=(size_t)c->table[at]-1;
        if (c->groups[g].hash==h && same_group(c,c->groups[g].row,current_int)) break;
        at=(at+1)&(c->slots-1);
      }
      if (!c->table[at]) {
        if (c->ng==c->capacity) long_grow(c);
        g=c->ng++;
        c->groups[g]=(long_group){.row=i,.hash=h,.sum=0,.missing=0};
        c->table[at]=(uint32_t)(g+1);
      } else g=(size_t)c->table[at]-1;
    }
    double value;
    if (score_is_real) value=score_real ? score_real[i] : REAL_ELT(c->value,i);
    else { int x=score_int ? score_int[i] : integer_elt(c->value,i); value=x==NA_INTEGER ? NA_REAL : x; }
    if (ISNAN(value)) {
      if (!c->narm) {
        unsigned char kind=R_IsNA(value) ? 2 : 1;
        if (kind>c->groups[g].missing) c->groups[g].missing=kind;
      }
    } else c->groups[g].sum+=(long double)value;
  }
build_output:
  SEXP ans=PROTECT(allocVector(VECSXP,c->nk+1));
  for (int j=0; j<c->nk; j++) {
    SEXP src=VECTOR_ELT(c->x,INTEGER(c->by)[j]-1);
    SET_VECTOR_ELT(ans,j,allocVector(TYPEOF(src),c->ng));
    SEXP out=VECTOR_ELT(ans,j);
    copyMostAttrib(src,out);
    setAttrib(out,R_NamesSymbol,R_NilValue);
    for (size_t g=0; g<c->ng; g++) {
      if (!(g & 65535)) R_CheckUserInterrupt();
      R_xlen_t row=c->groups[g].row;
      if (TYPEOF(src)==STRSXP) SET_STRING_ELT(out,g,STRING_ELT(src,row));
      else if (TYPEOF(src)==INTSXP) INTEGER(out)[g]=INTEGER_ELT(src,row);
      else LOGICAL(out)[g]=LOGICAL_ELT(src,row);
    }
  }
  bool as_integer=TYPEOF(c->value)!=REALSXP;
  for (size_t g=0; as_integer && g<c->ng; g++)
    if (!c->groups[g].missing && (c->groups[g].sum>INT_MAX || c->groups[g].sum<=INT_MIN)) as_integer=false;
  SET_VECTOR_ELT(ans,c->nk,allocVector(as_integer ? INTSXP : REALSXP,c->ng));
  SEXP sums=VECTOR_ELT(ans,c->nk);
  for (size_t g=0; g<c->ng; g++) {
    if (!(g & 65535)) R_CheckUserInterrupt();
    if (as_integer) INTEGER(sums)[g]=c->groups[g].missing ? NA_INTEGER : (int)c->groups[g].sum;
    else REAL(sums)[g]=c->groups[g].missing==2 ? NA_REAL : c->groups[g].missing==1 ? R_NaN : (double)c->groups[g].sum;
  }
  UNPROTECT(3);
  return ans;
}

SEXP long_sum(SEXP x, SEXP by, SEXP value, SEXP narm, SEXP maxgroups) {
  R_xlen_t n=long_rows(x);
  if (TYPEOF(by)!=INTSXP || !XLENGTH(by) || XLENGTH(by)>=INT_MAX) long_error("by must contain key column indices");
  if (TYPEOF(value)!=INTSXP || XLENGTH(value)!=1 || INTEGER(value)[0]<1 || INTEGER(value)[0]>XLENGTH(x))
    long_error("invalid value column index");
  if (!IS_TRUE_OR_FALSE(narm)) long_error("na.rm must be TRUE or FALSE");
  if (TYPEOF(maxgroups)!=INTSXP || XLENGTH(maxgroups)!=1 || INTEGER(maxgroups)[0]<1 || INTEGER(maxgroups)[0]>=INT_MAX)
    long_error("max.groups must be a positive integer below 2^31-1");
  for (R_xlen_t j=0; j<XLENGTH(by); j++) {
    int index=INTEGER(by)[j];
    if (index<1 || index>XLENGTH(x)) long_error("grouping column index out of range");
    SEXP col=VECTOR_ELT(x,index-1);
    if (TYPEOF(col)!=INTSXP && TYPEOF(col)!=LGLSXP && TYPEOF(col)!=STRSXP)
      long_error("grouping keys must be integer, logical, character or factor; numeric keys are not yet supported");
    if (inherits(col,"factor")) {
      SEXP levels=getAttrib(col,R_LevelsSymbol);
      if (TYPEOF(col)!=INTSXP || TYPEOF(levels)!=STRSXP || XLENGTH(levels)>INT_MAX)
        long_error("invalid grouping factor");
    }
    if (!isNull(getAttrib(col,R_DimSymbol)) || (OBJECT(col) && !inherits(col,"factor")))
      long_error("unsupported grouping column class or dimensions");
  }
  SEXP score=VECTOR_ELT(x,INTEGER(value)[0]-1);
  if ((TYPEOF(score)!=INTSXP && TYPEOF(score)!=LGLSXP && TYPEOF(score)!=REALSXP) || OBJECT(score) || !isNull(getAttrib(score,R_DimSymbol)))
    long_error("value must be an unclassed integer, logical or double vector");
  long_ctx ctx={.x=x,.by=by,.value=score,.nk=(int)XLENGTH(by),.max_groups=INTEGER(maxgroups)[0],
                .narm=LOGICAL(narm)[0],.n=n};
  if (ctx.nk==1) {
    SEXP key=VECTOR_ELT(x,INTEGER(by)[0]-1);
    if (inherits(key,"factor") && XLENGTH(getAttrib(key,R_LevelsSymbol))<=1000000) {
      ctx.factor_fast=true;
      ctx.factor_nlevels=(int)XLENGTH(getAttrib(key,R_LevelsSymbol));
    }
  }
  return R_UnwindProtect(long_sum_body,&ctx,long_cleanup,&ctx,NULL);
}
