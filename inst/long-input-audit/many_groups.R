if (!identical(Sys.getenv("DATATABLE_RUN_LONG_TESTS"),"true")) stop("Set DATATABLE_RUN_LONG_TESTS=true to run this opt-in audit")
library(data.table,lib.loc=Sys.getenv("DATATABLE_LONG_TEST_LIB",unset=NA_character_))
setDTthreads(2)
n=5000000L
a=list(seqnames=factor(rep_len(c("chr1","chr2","chrX"),n)),start=seq_len(n),
       strand=factor(rep_len(c("+","-"),n)),
       cigar=rep_len(c("100M","99M1S","50M1I49M"),n),score=rep_len(1:7,n))
cat("10 million input rows / 5 million distinct four-key groups\n")
print(system.time(x<-rbindlist(list(a,a),long=TRUE)))
print(system.time(result<-x[,.(score=sum(score)),by=.(seqnames,start,strand,cigar)]))
stopifnot(nrow(result)==n,identical(result$score,a$score*2L))
for (k in c("seqnames","start","strand","cigar")) stopifnot(identical(result[[k]],a[[k]]))
cat("Many-group comparison PASSED\n")
