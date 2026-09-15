if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
library(data.table,lib.loc=Sys.getenv("DATATABLE_LONG_TEST_LIB",unset=NA_character_))
setDTthreads(2)
dyn.load("boundary_fixture.so")
fixture=function(n,split=n) .Call("make_fixture",as.double(n),as.double(split))
string_fixture=function(n,split) .Call("make_string_fixture",as.double(n),as.double(split))
limit=as.double(.Machine$integer.max)
cat("Multi-key long scan started:",format(Sys.time()),"\n")
# Lazy test-only columns have real long lengths and implement only wide Elt
# access, not materialization. Production reducer still visits every row.
n=limit+3
x=list(seqnames=structure(fixture(n),levels=c("chr1","unused"),class="factor"),
       start=fixture(n), strand=structure(fixture(n),levels=c("+","-","*"),class="factor"),
       cigar=string_fixture(n,limit+1),score=fixture(n))
print(system.time(result<-long_group_sum(x,c("seqnames","start","strand","cigar"))))
stopifnot(nrow(result)==2L,identical(result$score,c(limit+1,2)),
          identical(result$cigar,c("100M","99M1S")),
          identical(levels(result$seqnames),c("chr1","unused")),
          identical(as.character(result$strand),c("+","+")))
print(result)
cat("Long factor/character/CIGAR test PASSED:",format(Sys.time()),"\n")
