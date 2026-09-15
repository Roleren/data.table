# Restricted long intermediates deliberately do NOT inherit data.table or
# data.frame: unported native methods must never see their long columns.
getDTrowindex = function(x=NULL) {
  bits=.Call(Clong_index_bits)
  object_bits=if (is.null(x)) NULL else if (inherits(x,"data.table_long")) bits else if (is.data.table(x)) 32L else
    stopf("x must be NULL, a data.table or a restricted data.table_long")
  list(api_version=1L, mode="restricted-long-input", default_index_bits=32L,
       long_input_index_bits=bits, output_index_bits=32L,
       max_output_groups=.Machine$integer.max-1L,
       long_rbindlist=bits>32L, long_group_sum=bits>32L,
       full_long_vector_support=FALSE, object_index_bits=object_bits)
}

.long_flag = function(x, name) {
  if (!is.logical(x) || length(x)!=1L || is.na(x) || !is.null(dim(x)))
    stopf("%s must be TRUE or FALSE", name)
}

.long_column = function(x) {
  if (!is.null(dim(x))) stopf("Long binding does not support matrix/array columns")
  if (is.factor(x)) {
    if (is.ordered(x)) stopf("Long binding does not yet support ordered factors")
    if (typeof(x)!="integer" || !is.character(levels(x)) || anyNA(levels(x)) || anyDuplicated(levels(x)))
      stopf("Long binding requires factors with unique, non-missing levels")
    return("factor")
  }
  if (is.object(x) || !typeof(x) %chin% c("logical", "integer", "double", "character"))
    stopf("Long binding supports only unclassed logical/integer/double/character columns and factors")
  typeof(x)
}

.long_bind = function(l, use.names, fill, idcol, ignore.attr) {
  .long_flag(fill, "fill")
  .long_flag(ignore.attr, "ignore.attr")
  if (fill || !is.null(idcol) || ignore.attr)
    stopf("Long binding currently requires fill=FALSE, idcol=NULL and ignore.attr=FALSE")
  if (!is.logical(use.names) || length(use.names)!=1L || !is.null(dim(use.names)))
    stopf("use.names must be TRUE or FALSE")
  l = Filter(function(x) !is.null(x) && length(x)>0L, l)
  if (!length(l)) return(structure(list(), class="data.table_long"))
  nms = names(l[[1L]])
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms))
    stopf("Long binding requires unique, non-empty column names")
  l = lapply(l, function(x) {
    if (!is.list(x) || length(x)!=length(nms)) stopf("Long binding requires identical column counts")
    xn = names(x)
    if (is.null(xn) || anyNA(xn) || any(!nzchar(xn)) || anyDuplicated(xn))
      stopf("Long binding requires unique, non-empty column names")
    if (isTRUE(use.names)) {
      if (!setequal(xn,nms)) stopf("Long binding requires matching column names")
      x = lapply(match(nms,xn), function(j) x[[j]])
    } else {
      if (is.na(use.names) && !identical(xn,nms))
        stopf("Long binding with reordered names requires explicit use.names=TRUE or FALSE")
      x = lapply(seq_along(nms), function(j) x[[j]])
    }
    if (length(unique(vapply(x,length,0.0)))!=1L)
      stopf("Long binding requires equal column lengths within each input; recycling is unsupported")
    x
  })
  kinds = lapply(l, function(x) vapply(x,.long_column,""))
  proto = vector("list",length(nms))
  maps = lapply(l,function(x) vector("list",length(nms)))
  for (j in seq_along(nms)) {
    types = vapply(kinds, `[`, "", j)
    if (all(types=="factor")) {
      lev = unique(unlist(lapply(l,function(x) levels(x[[j]])),use.names=FALSE))
      if (is.null(lev)) lev=character()
      proto[[j]] = structure(integer(),levels=lev,class="factor")
      for (i in seq_along(l)) maps[[i]][[j]]=match(levels(l[[i]][[j]]),lev)
    } else if (all(types %chin% c("factor","character"))) {
      proto[[j]]=character()
    } else if (all(types %chin% c("logical","integer","double"))) {
      proto[[j]]=switch(if ("double" %chin% types) "double" else if ("integer" %chin% types) "integer" else "logical",
                         double=double(),integer=integer(),logical=logical())
    } else stopf("Long binding column '%s' has incompatible types",nms[j])
  }
  names(proto)=nms
  ans=.Call(Clong_bind,l,proto,maps)
  structure(ans,class="data.table_long")
}

dim.data.table_long = function(x) c(.Call(Clong_nrow,x),length(x))

print.data.table_long = function(x, ...) {
  catf("Restricted long table: %s rows x %s columns\n",format(nrow(x),scientific=FALSE),length(x))
  catf("Columns: %s\n",paste(names(x),collapse=", "))
  catf("Use grouped sum() or long_group_sum(); general data.table operations are unsupported.\n")
  invisible(x)
}

as.data.table.data.table_long = function(x, ...) {
  stopf("A restricted long table cannot be converted to a general data.table; aggregate to a short result first")
}

as.data.frame.data.table_long = function(x, ...) {
  stopf("A restricted long table cannot be converted to data.frame; aggregate to a short result first")
}

long_group_sum = function(x, by, value="score", na.rm=FALSE, name=value,
                          max.groups=.Machine$integer.max-1L, keyby=FALSE) {
  if (!is.list(x) || !length(x)) stopf("x must be a non-empty list of columns")
  nms=names(x)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms))
    stopf("Long aggregation requires unique, non-empty column names")
  if (!is.character(by) || !length(by) || anyNA(by) || anyDuplicated(by) || any(!by %chin% nms))
    stopf("by must name existing, non-duplicated grouping columns")
  if (!is.character(value) || length(value)!=1L || is.na(value) || !value %chin% nms)
    stopf("value must name one existing score column")
  if (!is.character(name) || length(name)!=1L || is.na(name) || !nzchar(name) || name %chin% by)
    stopf("name must be one non-empty output name distinct from grouping columns")
  .long_flag(na.rm,"na.rm")
  .long_flag(keyby,"keyby")
  if (!is.numeric(max.groups) || is.object(max.groups) || !is.null(dim(max.groups)) || length(max.groups)!=1L ||
      is.na(max.groups) || !is.finite(max.groups) || max.groups<1 || max.groups>=.Machine$integer.max ||
      max.groups!=trunc(max.groups)) stopf("max.groups must be a positive whole number below 2^31-1")
  for (j in match(by,nms)) .long_column(x[[j]])
  ans=.Call(Clong_sum,x,match(by,nms),match(value,nms),na.rm,as.integer(max.groups))
  names(ans)=c(by,name)
  setDT(ans)
  if (keyby) setkeyv(ans,by)
  ans[]
}

`[.data.table_long` = function(x, i, j, by, keyby, ...) {
  if (length(list(...))) stopf("Additional arguments are unsupported for restricted long tables")
  if (!missing(i)) {
    if (missing(j) && missing(by) && missing(keyby) && is.numeric(i) && length(i)>1L &&
        all(is.finite(i)) && all(i==trunc(i)) && all(i>0) && !anyDuplicated(i) &&
        all(i<=.Call(Clong_nrow,x))) {
      ii=as.double(i)
      if (any(ii>.Machine$integer.max)) stopf("Long row subset indices must fit the short output limit")
      return(structure(lapply(x,function(col) col[as.integer(ii)]),class="data.table_long"))
    }
    stopf("Row subsetting/joins are unsupported for restricted long tables")
  }
  if (missing(j) && missing(by) && missing(keyby)) return(x)
  if (missing(j) || (missing(by) && missing(keyby)) || (!missing(by) && !missing(keyby)))
    stopf("Restricted long tables require one grouped sum and exactly one of by/keyby")
  env=parent.frame()
  b=if (!missing(by)) substitute(by) else substitute(keyby)
  if (is.call(b) && is.symbol(b[[1L]]) && as.character(b[[1L]]) %chin% c(".","list")) {
    cols=as.list(b)[-1L]
    if (!length(cols) || !is.null(names(cols)) || !all(vapply(cols,is.symbol,FALSE)))
      stopf("Long by/keyby supports only unnamed column symbols or a character vector")
    keys=vapply(cols,as.character,"")
  } else if (is.symbol(b) && as.character(b) %chin% names(x)) keys=as.character(b)
  else keys=eval(b,env)
  q=substitute(j)
  out="V1"
  if (is.call(q) && is.symbol(q[[1L]]) && as.character(q[[1L]]) %chin% c(".","list")) {
    if (length(q)!=2L) stopf("Restricted long tables support exactly one sum()")
    if (!is.null(names(q)) && nzchar(names(q)[2L])) out=names(q)[2L]
    q=q[[2L]]
  }
  if (!is.call(q) || !identical(q[[1L]],as.name("sum")) || !length(q) %in% 2:3 || !is.symbol(q[[2L]]))
    stopf("Restricted long tables support only sum(column) or .(name=sum(column, na.rm=TRUE/FALSE))")
  if (!is.null(names(q)) && identical(names(q)[2L],"na.rm"))
    stopf("The first sum() argument must be a score column, not na.rm")
  if (!identical(get("sum",envir=env,inherits=TRUE),base::sum))
    stopf("Restricted long aggregation requires base::sum, not a masked sum function")
  narm=FALSE
  if (length(q)==3L) {
    if (is.null(names(q)) || names(q)[3L]!="na.rm") stopf("Only the named na.rm argument is supported by long sum()")
    narm=eval(q[[3L]],env)
  }
  long_group_sum(x,keys,value=as.character(q[[2L]]),na.rm=narm,name=out,keyby=!missing(keyby))
}

`[<-.data.table_long` = function(x, ..., value) stopf("Mutation of restricted long tables is unsupported")
`[[<-.data.table_long` = function(x, ..., value) stopf("Mutation of restricted long tables is unsupported")
`$<-.data.table_long` = function(x, ..., value) stopf("Mutation of restricted long tables is unsupported")
