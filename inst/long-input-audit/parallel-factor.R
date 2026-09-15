if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
args=commandArgs(TRUE)
library(data.table,lib.loc=args[1])
dyn.load("boundary_fixture.so")
fixture=function(n,split=n) .Call("make_fixture",as.double(n),as.double(split))
n=10000001L
key=structure(rep(c(1L,2L,NA_integer_),length.out=n),levels=c("a","b"),class="factor")
for (threads in c(1L,6L)) {
  setDTthreads(threads)
  for (kind in c("integer","double","logical","lazy")) {
    score=switch(kind,integer=rep(1L,n),double=rep(1,n),logical=rep(TRUE,n),lazy=fixture(n))
    if(kind=="double") score[c(1L,4L,7L)]=c(NaN,NA,Inf)
    if(kind=="integer") score[c(1L,4L)]=NA_integer_
    for(narm in c(FALSE,TRUE)) {
      got=long_group_sum(list(key=key,score=score),"key",na.rm=narm)
      if(kind=="lazy") expected=c(3333334L,3333334L,3333333L) else
        expected=vapply(list(seq.int(1L,n,3L),seq.int(2L,n,3L),seq.int(3L,n,3L)),
                        function(i) sum(score[i],na.rm=narm),numeric(1))
      stopifnot(identical(as.character(got$key),c("a","b",NA_character_)),
                isTRUE(all.equal(got$score,expected)))
    }
    rm(score);gc()
  }
}
for(code in c(0L,3L,-1L)) {
  # Assignment to factor validates; construct corrupt native codes explicitly.
  bad=unclass(key);bad[n]=code;attributes(bad)=attributes(key)
  error=tryCatch(long_group_sum(list(key=bad,score=rep(1L,n)),"key"),error=identity)
  stopifnot(inherits(error,"error"),grepl("factor code out of range",conditionMessage(error)))
}
cat("Large factor branch, invalid codes, integer/double/logical scores, NA/NaN, and ALTREP fallback PASSED\n")
