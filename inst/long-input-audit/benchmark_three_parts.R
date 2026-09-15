if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
args=commandArgs(TRUE)
method=args[1L]; run=as.integer(args[2L]); threads=as.integer(args[3L])
stopifnot(method %in% c("old","new"),!is.na(run),threads>=1L)
# Old uses the untouched baseline installation, not the new fork.
library(data.table,lib.loc=if (method=="old") Sys.getenv("DATATABLE_OLD_LIB","lib-before") else Sys.getenv("DATATABLE_LONG_TEST_LIB","lib-after"))
setDTthreads(threads)
n=125000000L
cat("Method:",method,"run:",run,"rows per partition:",n,"threads:",getDTthreads(),"\n")
cat("Input construction excluded from timings; all six columns physically allocated.\n")
parts=lapply(1:3,function(i) {
  list(other_column=structure(rep_len(1:3,n),levels=c("A","B","C"),class="factor"),
       score=rep_len(1:5,n))
})
gc()
stages=list()
timed=function(label,expr) {
  start=proc.time()
  ans=force(expr)
  elapsed=(proc.time()-start)[["elapsed"]]
  stages[[length(stages)+1L]] <<- data.frame(method=method,run=run,threads=threads,
    rows_per_partition=n,stage=label,elapsed_seconds=elapsed)
  cat(label,":",elapsed,"seconds\n")
  ans
}
start_total=proc.time()
if (method=="old") {
  merged=timed("bind_1_2",rbindlist(parts[1:2]))
  partial=timed("sum_1_2",merged[,.(score=sum(score)),by=other_column])
  rm(merged);gc()
  merged=timed("bind_partial_3",rbindlist(list(partial,parts[[3L]])))
  result=timed("sum_partial_3",merged[,.(score=sum(score)),by=other_column])
} else {
  # Explicit forcing selects the exact 64-bit code on this sub-boundary test.
  merged=timed("bind_1_2_3",rbindlist(parts,long=TRUE))
  result=timed("sum_1_2_3",merged[,.(score=sum(score)),by=other_column])
}
total=(proc.time()-start_total)[["elapsed"]]
# Independent expected sums from the 15-row joint period plus its remainder.
period=data.table(other_column=factor(rep_len(c("A","B","C"),15L),levels=c("A","B","C")),score=rep_len(1:5,15L))
expected=period[,.(score=as.double(sum(score))*(n%/%15L)*3),by=other_column]
remainder=period[seq_len(n%%15L),.(extra=sum(score)*3),by=other_column]
expected[remainder,on="other_column",score:=score+i.extra]
stopifnot(identical(as.character(result$other_column),as.character(expected$other_column)),
          identical(as.double(result$score),expected$score))
print(result)
cat("TOTAL (includes intermediate cleanup, excludes setup and validation):",total,"seconds\n")
stages[[length(stages)+1L]]=data.frame(method=method,run=run,threads=threads,
  rows_per_partition=n,stage="total",elapsed_seconds=total)
write.csv(do.call(rbind,stages),sprintf("three_parts_%s_%s_%s_threads.csv",method,run,threads),row.names=FALSE)
cat("Correctness PASSED\n")
