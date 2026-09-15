\name{long_group_sum}
\alias{long_group_sum}
\alias{data.table_long}
\alias{dim.data.table_long}
\alias{print.data.table_long}
\alias{as.data.table.data.table_long}
\alias{as.data.frame.data.table_long}
\alias{[.data.table_long}
\alias{[<-.data.table_long}
\alias{[[<-.data.table_long}
\alias{$<-.data.table_long}
\title{Experimental long-input, short-output grouped sum}
\description{
Private-fork functionality for combining more than \code{2^31-1} input rows
when the distinct grouping keys fit in an ordinary short \code{data.table}.
This is not general long-vector support for \code{data.table}.
}
\usage{
long_group_sum(x, by, value="score", na.rm=FALSE, name=value,
               max.groups=.Machine$integer.max-1L, keyby=FALSE)
}
\arguments{
\item{x}{A named list of equal-length columns, including a restricted
\code{data.table_long} returned by \code{rbindlist(..., long=TRUE)}.}
\item{by}{Character vector naming one or more grouping columns. Supported keys
are unclassed integer, logical or character vectors, and unordered factors.
Double keys, ordered factors, dates, integer64 and list keys are unsupported.}
\item{value}{Name of one unclassed integer, logical or double score column.}
\item{na.rm}{Single non-missing logical. Remove NA and NaN scores before summing.}
\item{name}{Output score-column name, distinct from the grouping columns.}
\item{max.groups}{Positive whole-number limit on output groups, strictly below
\code{2^31-1}. Exceeding it aborts without returning a partial result. This is
not a RAM budget: allocation can fail before this many groups are found.}
\item{keyby}{Single non-missing logical. Set the output key to \code{by} and
sort accordingly. Otherwise retain first-observed group order.}
}
\details{
Every listed key participates in equality; CIGAR strings are neither ignored
nor normalized. Missing keys group together. Character keys are compared as
UTF-8; non-ASCII byte-encoded strings are rejected. Unused factor levels are
retained. The reducer uses wide input offsets, including for groups with more
than \code{2^31-1} members and representatives first occurring beyond that
offset. Only output group identifiers are restricted to short integers.

Accumulation uses long double. Integer/logical input produces integer sums
when all sums fit, otherwise the entire score output is promoted to double.
Double input produces double output. With \code{na.rm=FALSE}, an NA takes
precedence over NaN; otherwise an all-missing group sums to zero. Infinite
values follow ordinary sum arithmetic. Integer totals above the exact range
of double cannot in general be represented exactly in the returned column.

A restricted intermediate also accepts
\code{x[, .(score=sum(score)), by=.(seqnames,start,strand,cigar)]},
\code{x[, sum(score), by=keys]}, and corresponding \code{keyby} forms.
Only one sum over a column symbol is supported; its only optional argument
is named \code{na.rm}. A masked \code{sum} function is rejected. Computed or
renamed grouping expressions, row subsetting, joins, mutation and other
aggregations are unsupported. \code{x[]} returns the restricted object itself.
Column extraction with \code{[[} or \code{$} exposes the underlying vector.

The restricted class deliberately does not inherit from \code{data.table} or
\code{data.frame}. Conversion through \code{as.data.table}, \code{as.data.frame}
or \code{setDT} is refused. Do not manually change the class to bypass these
guards. General operations are only supported after reduction to the ordinary
short result. Consumers relying on data.table S3/S4 dispatch must explicitly
call this reducer first; installing the fork alone does not make them long-safe.

The multi-key hash reducer is single-threaded and memory-resident. It caches
column access and uses a bounded cache of character hashes, without allocating
an input-length row-index or encoded-string vector. Group order and per-group
addition order are unchanged. The specialized small single-factor path can
use parallel partial sums for materialized inputs; floating-point rounding
can consequently depend on thread count. ALTREP inputs without data pointers
use the serial accessor path, never R accessors from worker threads. Binding
allocates full-length columns, and reduction additionally needs memory
proportional to the number of distinct groups, with temporary peaks when
growing the hash table and creating output. A short final row count is
necessary but not sufficient for the operation to fit in RAM. There is no
automatic filtering, spill-to-disk, or partial result on allocation failure.
Native hash allocations are released on errors and ordinary R interrupts.
Hard process termination cannot run R cleanup handlers.
}
\value{An ordinary short \code{data.table} containing the grouping columns and
one summed column, even when input was long.}
\seealso{\code{\link{rbindlist}}}
\examples{
a = list(seqnames=factor(c("chr1","chr1")), start=c(10L,10L),
         strand=c("+","+"), cigar=c("100M","100M"), score=c(2L,3L))
x = rbindlist(list(a,a), long=TRUE)
x[, .(score=sum(score)), by=.(seqnames,start,strand,cigar)]
long_group_sum(x, c("seqnames","start","strand","cigar"))
}
