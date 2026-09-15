if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
library(data.table,lib.loc=Sys.getenv("DATATABLE_LONG_TEST_LIB",unset=NA_character_))
setDTthreads(2)
gctorture2(7L)
for (i in 1:8) {
  a=list(k=factor(c("b","a",NA)),s=c("100M","99M1S",NA),score=c(1L,2L,NA_integer_))
  x=rbindlist(list(a,a),long=TRUE)
  y=x[,.(score=sum(score,na.rm=TRUE)),by=.(k,s)]
  stopifnot(identical(y$score,c(2L,4L,0L)))
  err=tryCatch(long_group_sum(x,c("k","s"),max.groups=1L),error=identity)
  stopifnot(inherits(err,"error"))
}
gctorture2(0L)
cat("GC stress plus native error recovery PASSED\n")
