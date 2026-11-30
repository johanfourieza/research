# Missing guilder/stuiver separator: never change raw strings. Enumerate one or
# two digit-run repairs and accept only a unique solution to the stated side total.
colon_options_v3 <- function(raw, amount) {
 if(is.na(amount) || amount<10 || amount!=floor(amount))return(numeric())
 s<-gsub('[[:space:]]','',raw)
 if(!grepl('^[^0-9]*[0-9]+:[^0-9]*$',s))return(numeric())
 digits<-as.character(as.integer(amount));n<-nchar(digits)
 vals<-vapply(seq_len(min(2,n-1)),function(k){
  st<-as.numeric(substr(digits,n-k+1,n));g<-as.numeric(substr(digits,1,n-k))
  if(st<20)g+st/20 else NA_real_
 },numeric(1))
 unique(vals[!is.na(vals) & vals>0 & amount/vals>=5 & amount/vals<=120])
}
colon_side_v3 <- function(e, side) {
 ids<-which(e$side==side & !e$category %in% c('stated_total','zero_placeholder','amount_only'))
 tt<-unique(na.omit(e$amount[e$side==side & e$category=='stated_total']))
 terminal<-tail(which(e$side==side),1)
 terminal_total<-integer()
 if(!length(tt) && length(ids)>=2 && length(terminal) &&
    e$category[terminal]=='amount_only' && is.finite(e$amount[terminal]) &&
    !nzchar(e$description_raw[terminal]) && !nzchar(e$date_raw[terminal])) {
  tt<-e$amount[terminal];terminal_total<-terminal
 }
 opts<-lapply(ids,function(j)colon_options_v3(e$amount_raw[j],e$amount[j]))
 changes<-do.call(rbind,lapply(seq_along(ids),function(k){
  if(!length(opts[[k]]))return(NULL)
  data.frame(j=ids[k],value=opts[[k]],delta=e$amount[ids[k]]-opts[[k]])
 }))
 solutions<-list()
 if(length(tt)==1 && !anyNA(e$amount[ids]) && !is.null(changes)) {
  excess<-sum(e$amount[ids])-tt
  if(excess>.01) {
   for(k in seq_len(nrow(changes))) {
    if(abs(changes$delta[k]-excess)<1e-7)solutions[[length(solutions)+1]]<-changes[k,]
    if(k<nrow(changes))for(l in (k+1):nrow(changes))
     if(changes$j[k]!=changes$j[l] && abs(changes$delta[k]+changes$delta[l]-excess)<1e-7)
      solutions[[length(solutions)+1]]<-changes[c(k,l),]
   }
  }
 }
 list(total=if(length(tt)==1)tt else NA_real_,solutions=solutions,options=changes,terminal_total=terminal_total)
}
