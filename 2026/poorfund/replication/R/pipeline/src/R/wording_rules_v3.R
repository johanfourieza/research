# Shared wording rules; accept raw text or punctuation-normalised keys.
source('src/R/text_keys_v3.R')
# Cash wording outranks a contra folio. A cash-labelled carry-forward requires
# an independently matching later opening (other receipts may also be present).
# A separate noncash closing or explicit interest/term receipt rules it out.
cassa_categories_v3 <- function(e, later_openings=numeric()) {
 k<-tolower(ascii_v3(e$description_raw));cap<-capital_wording_v3(k)
 cash<-e$side=='credit' & grepl('cassa',k) & e$category=='closing'
 separate<-any(e$side=='credit' & e$category=='closing' & !grepl('cassa',k))
 debit<-sum(e$amount[e$side=='debit' & !e$category %in% c('stated_total','amount_only','zero_placeholder')])
 for(j in which(cash)) {
  intr<-grepl('intrest|interest|interess|int[ :]+t|renten?',k[j])
  term<-is.finite(duration_v3(k[j]))
  reduction<-grepl('af[f]?legg|af[f]?kort|af[f]?cort|afgele|afgedaan|afdoen|voldoen|afgelost',k[j])
  interest_base<-grepl('(intrest|interest|interess).*van.*cap|intrest.*capt',k[j]) && !grepl('cap.*en.*int',k[j])
  receipt<-(intr || term) && (!cap[j] || interest_base) && !reduction
  # Some early closings name BOTH cassa and the capital account of the poor.
  # December, folio 1, explicit capital-account wording and a reconciled balance
  # independently identify that carry-forward, even when the later name varies.
  other_credits<-sum(e$amount[e$side=='credit' & seq_len(nrow(e))!=j & !e$category %in% c('stated_total','amount_only','zero_placeholder')])
  capital_close<-grepl('capit[a-z]* der arm',k[j]) && e$folio_raw[j]=='1' &&
   grepl('dec|x.?ber|xb',tolower(ascii_v3(e$date_raw[j]))) &&
   isTRUE(abs(debit-other_credits-e$amount[j])<.01)
  carry<-!separate && !receipt && !reduction &&
   (capital_close || any(abs(later_openings-e$amount[j])<.01,na.rm=TRUE))
  e$category[j]<-if(carry)'closing' else if(receipt)'interest_paid' else
   if(reduction && !intr && !term)'principal_repaid' else
   if(is.finite(principal_reduction_v3(k[j])) || (cap[j] && reduction))'mixed_repayment' else 'unallocated_receipt'
 }
 e
}
capital_wording_v3 <- function(x) {
 grepl('(^|[^a-z])t?cap(it[a-z]*|t[a-z]*|[ :]+[lt]\\b)|caital',tolower(ascii_v3(x)),perl=TRUE)
}
# A sum explicitly paid down is not the base earning the stated interest.
principal_reduction_v3 <- function(x) {
 x<-tolower(ascii_v3(x))
 # "nevensgemelde" means aforementioned, not "nevens" (together with).
 x<-gsub('nevensgem[a-z]*[:.]?[a-z]*','voornoemde',x)
 # Do not skip across interest wording to a later "interest on fX" base.
 m<-stringr::str_match(x,'af[f]?(?:legg|kort)[a-z]*\\s+van\\s*(?:(?!intrest|interest|interess|rent|nevens|bene|jaar|maand)[^0-9])*?([0-9]+):')[,2]
 # A separate component can precede the reduction wording without a capital
 # noun: "1 jaar intrest en f240:-- over affkorting".
 after<-stringr::str_match(x,'(?:intrest|interest|interess|rente?)\\s+en\\s*[^0-9]*([0-9]+):[- :0-9]*over\\s+af[f]?kort')[,2]
 primary<-ifelse(capital_wording_v3(x),as.numeric(m),NA_real_)
 ifelse(is.na(primary),as.numeric(after),primary)
}
duration_v3 <- function(txt) {
 txt<-tolower(ascii_v3(txt))
 words<-c(een='1',twee='2',drie='3',vier='4',vijf='5',vyf='5',ses='6',zes='6',seven='7',seeven='7',zeven='7',acht='8',neegen='9',negen='9',tien='10',thien='10',elff='11',elf='11',twaalf='12',derthien='13')
 for(w in names(words))txt<-gsub(paste0('\\b',w,'\\b'),words[[w]],txt)
 # ICU writes vulgar fractions as ASCII fractions. Replace the entire mixed
 # number before matching a unit, so the denominator cannot become the term.
 txt<-gsub('\u2044','/',txt,fixed=TRUE)
 txt<-stringr::str_replace_all(txt,'(?:[0-9]+\\s+)?[0-9]+/[0-9]+',function(z) {
  vapply(z,function(a){b<-strsplit(trimws(a),'\\s+')[[1]];f<-as.numeric(strsplit(tail(b,1),'/',fixed=TRUE)[[1]]);as.character(if(length(b)>1)as.numeric(b[1])+f[1]/f[2] else f[1]/f[2])},character(1))
 })
 val<-function(p){m<-stringr::str_match(txt,p)[,2];if(is.na(m))0 else as.numeric(m)}
 n<-'([0-9]+(?:\\.[0-9]+)?)\\s*'
 v<-val(paste0(n,'(?:jaar|jaer|jaren)'))+val(paste0(n,'(?:/m|maand|maant|m:)'))/12+val(paste0(n,'(?:/d|dag|daag)'))/360
 if(v>0)v else NA_real_
}
