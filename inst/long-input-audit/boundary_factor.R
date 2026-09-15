if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
library(data.table,lib.loc=Sys.getenv("DATATABLE_LONG_TEST_LIB",unset=NA_character_))
setDTthreads(2)
dyn.load("boundary_fixture.so")
fixture=function(n) .Call("make_fixture",as.double(n),as.double(n))
n=floor(as.double(.Machine$integer.max)/3)+1
factor_part=function(lev) list(other_column=structure(fixture(n),levels=lev,class="factor"),score=fixture(n))
# Lazy input fixtures keep this within the local RAM budget. Both bound
# columns are physically allocated; all rows are copied, validated and summed.
parts=list(factor_part(c("A","B","C")),factor_part(c("C","A","B")),factor_part(c("A","B","C")))
cat("Three factor+score partitions of",n,"rows; total",n*3,"\n")
print(system.time(x<-rbindlist(parts)))
stopifnot(nrow(x)==3*n,identical(class(x),"data.table_long"))
probe=c(1,n,n+1,2*n,2*n+1,3*n)
stopifnot(identical(as.character(x$other_column[probe]),c("A","A","C","C","A","A")))
print(system.time(result<-x[,.(score=sum(score)),by=other_column]))
stopifnot(identical(as.character(result$other_column),c("A","C")),
          identical(as.double(result$score),c(2*n,n)))
print(result)
cat("Actual long factor identity/remapping and score copy PASSED\n")
