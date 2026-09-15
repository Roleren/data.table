\name{getDTrowindex}
\alias{getDTrowindex}
\title{Query row-index capabilities of this private fork}
\description{A read-only, allocation-light capability query for consumers such
as ORFik. It reports both package capabilities and, optionally, the indexing
path used by an object. It does not switch a global indexing mode.}
\usage{getDTrowindex(x=NULL)}
\arguments{\item{x}{Optional ordinary \code{data.table} or restricted
\code{data.table_long}. NULL queries package capabilities only.}}
\value{A named list with the following stable fields (API version 1):
\item{api_version}{Integer capability-interface version, currently 1.}
\item{mode}{\code{"restricted-long-input"}; not general long-table support.}
\item{default_index_bits}{32: ordinary data.table operations remain short-indexed.}
\item{long_input_index_bits}{64 on long-vector-enabled R builds, otherwise 32;
queried from the compiled native code.}
\item{output_index_bits}{32: aggregation produces ordinary short tables.}
\item{max_output_groups}{\code{2^31-2}, the restricted reducer's maximum.}
\item{long_rbindlist}{Whether the restricted binder accepts long row counts.}
\item{long_group_sum}{Whether the restricted grouped sum accepts long input.}
\item{full_long_vector_support}{FALSE. Other operations are not made long-safe.}
\item{object_index_bits}{NULL if no object supplied; otherwise 32 for an ordinary
table or \code{long_input_index_bits} for a restricted object. This describes
its implementation path, not its current number of rows.}}
\details{On an upstream package without this API, consumers should assume
32-bit row indexing. Check that the function is exported before calling it;
do not infer capabilities from the package version. Check the individual
operation flags before choosing a long path, and retain short-output and
memory limits. No columns are scanned or materialized by this query.}
\examples{
getDTrowindex()
x = rbindlist(list(list(k=1L, score=2L)), long=TRUE)
getDTrowindex(x)$object_index_bits

# Compatible feature detection for consumers also supporting upstream builds:
supports_long = FALSE
if ("getDTrowindex" \%in\% getNamespaceExports("data.table")) {
  caps = getExportedValue("data.table", "getDTrowindex")()
  supports_long = isTRUE(caps$long_rbindlist) && isTRUE(caps$long_group_sum)
}
supports_long
}
\seealso{\code{\link{long_group_sum}}, \code{\link{rbindlist}}}
