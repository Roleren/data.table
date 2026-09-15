if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
library(data.table,lib.loc=Sys.getenv("DATATABLE_LONG_TEST_LIB",unset=NA_character_))
setDTthreads(2)
dyn.load("boundary_fixture.so")
fixture=function(n,split=n) .Call("make_fixture",as.double(n),as.double(split))
limit=as.double(.Machine$integer.max)
cat("Started:",format(Sys.time()),"\n")
# A real long input, a group exceeding INT_MAX, and a new representative
# strictly beyond INT_MAX. Only the source is lazy: binding allocates 8 GiB.
cat("Binding one long input plus a short input\n")
print(system.time(x<-rbindlist(list(list(k=fixture(limit+1)),list(k=2L)))))
stopifnot(inherits(x,"data.table_long"),nrow(x)==limit+2,
          x$k[limit+1]==1L,x$k[limit+2]==2L)
print(system.time(result<-x[,sum(k),by=k]))
stopifnot(identical(result$k,c(1L,2L)),identical(result$V1,c(limit+1,2)))
print(result)
rm(x);gc()
# All inputs individually short, combined output is genuinely long. Check
# rows at and on both sides of INT_MAX, then aggregate the actual allocation.
cat("Binding multiple short inputs into a long result\n")
print(system.time(x<-rbindlist(list(list(k=fixture(limit-1)),list(k=fixture(4,2))))))
stopifnot(nrow(x)==limit+3,identical(x$k[c(limit-1,limit,limit+1,limit+2,limit+3)],c(1L,1L,1L,2L,2L)))
print(system.time(result<-long_group_sum(x,"k",value="k",name="total")))
stopifnot(identical(result$k,c(1L,2L)),identical(result$total,c(limit+1,4)))
print(result)
rm(x);gc()
cat("Actual INT_MAX boundary tests PASSED:",format(Sys.time()),"\n")
