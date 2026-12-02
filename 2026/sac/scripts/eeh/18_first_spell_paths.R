source("10_setup.R")
say <- start_run("18_first_spell_paths")
s <- load_sac(FALSE,say)
s$date_discharge <- as.Date(s$date_discharge)

# End of observation of SERVICE is not necessarily the last date of ENTRY.
# Prefer a documented administrative cutoff supplied by the authors.
# Default: last dated calendar record in the two date fields, an explicit
# descriptive proxy. A missing cause/date NEVER by itself means still serving.
arg <- Sys.getenv("SAC_EXIT_CLOSE","")
explicit_close <- nzchar(arg)
close_date <- if(explicit_close) as.Date(arg,format="%Y-%m-%d") else
  max(c(s$date_enlist,s$date_discharge),na.rm=TRUE)
if(!is.finite(as.numeric(close_date)) || close_date<as.Date("1903-12-31"))
  stop("Invalid exit coverage endpoint for this cohort")
close_label <- if(explicit_close) "supplied service cutoff" else "last dated register record (proxy)"
say("Service endpoint=",as.character(close_date),"; ",close_label)

# 10 supplies first/next term and wage, but not the next date. Obtain the
# second DISTINCT attestation date on the same person key, without conditioning
# on a term or wage being recorded. No keys are written.
nd <- s %>% filter(!is.na(date_enlist)) %>% distinct(person,date_enlist) %>%
  arrange(person,date_enlist) %>% group_by(person) %>% slice(2L) %>%
  ungroup() %>% transmute(person,next_date=date_enlist)
d <- s %>% filter(first,date_enlist>=as.Date("1902-06-01"),
                  date_enlist<as.Date("1904-01-01"),contract_years %in% 1:3) %>%
  left_join(nd,by="person")
stopifnot(!anyDuplicated(d$person),all(d$later==!is.na(d$next_date)),
          all(d$next_date[!is.na(d$next_date)]>d$date_enlist[!is.na(d$next_date)]))

groups <- c("Other 1y","Other 3y","Afrikaner 1y","Afrikaner 3y","Both groups 2y")
states <- c("Dismissed within 180 days","Deserted within 180 days",
  "Dismissed or deserted later","Voluntary exit","Retrenched",
  "Medically unfit, died or transferred","Time expired, later spell",
  "Time expired, no later spell","Other or unclassified","Still serving at cutoff")
nexts <- c("One year","Two years","Three years","Other observed term","Term unrecorded")

# Clock for the 180-day split: recorded tenure (as in 03); nonnegative date
# difference only as fallback. For calendar censoring prefer a dated discharge.
# Use recorded duration as evidence of follow-up, never the *contract term*.
d <- d %>% mutate(
  group=case_when(contract_years==2 ~ groups[5],afr==0 & contract_years==1 ~ groups[1],
    afr==0 ~ groups[2],contract_years==1 ~ groups[3],TRUE ~ groups[4]),
  later_by_close=!is.na(next_date) & next_date<=close_date,
  bad_date=!is.na(date_discharge) & date_discharge<date_enlist,
  days=coalesce(if_else(is.finite(tenure_days) & tenure_days>=0,as.numeric(tenure_days),NA_real_),
                if_else(!bad_date,as.numeric(date_discharge-date_enlist),NA_real_)),
  through=coalesce(date_discharge,date_enlist+days),
  past_close=!is.na(through) & through>close_date,
  # If a later entry already occurred, do not assert the FIRST spell was
  # still running at the cutoff based on a conflicting end record.
  conflict=bad_date | (past_close & later_by_close),
  active=past_close & !later_by_close & !bad_date,
  # With a user-imposed cutoff do not backdate an untimed terminal report.
  # A later dated spell by cutoff provides an upper bound for the prior spell.
  undatable_at_cut=explicit_close & is.na(through) & !later_by_close,
  cause=discharge_cause_clean,
  state=case_when(
    conflict | undatable_at_cut ~ states[9],
    active ~ states[10],
    cause=="Dismissed" & days<=180 ~ states[1],
    cause=="Deserted" & days<=180 ~ states[2],
    cause %in% c("Dismissed","Deserted") & days>180 ~ states[3],
    cause %in% c("Purchase","Free discharge","Resigned") ~ states[4],
    cause=="Retrenched" ~ states[5],
    cause %in% c("Medically unfit","Deceased","Transfer") ~ states[6],
    cause=="Time expired" & later_by_close ~ states[7],
    cause=="Time expired" & !later_by_close ~ states[8],
    TRUE ~ states[9]),
  next_group=case_when(!later_by_close ~ NA_character_,is.na(next_term) ~ nexts[5],
    next_term==1 ~ nexts[1],next_term==2 ~ nexts[2],next_term==3 ~ nexts[3],
    TRUE ~ nexts[4]))
stopifnot(!anyNA(d$state),all(d$state %in% states),
          all((d$state==states[10])==d$active))

# Every cell present, including zero-count cells. Shares undefined when the
# denominator is zero. A next-term share uses RETURNERS, not all first entrants.
tab <- function(data,field,levels,panelname) {
  got <- data %>% count(group,category=.data[[field]],name="n")
  sk <- expand.grid(group=groups,category=levels,stringsAsFactors=FALSE)
  z <- left_join(sk,got,by=c("group","category")) %>%
    mutate(n=coalesce(n,0L)) %>% group_by(group) %>%
    mutate(denominator=sum(n),share=n/na_if(denominator,0L)) %>% ungroup() %>%
    mutate(panel=panelname,.before=1)
  stopifnot(sum(z$n)==nrow(data))
  z
}
ret <- filter(d,later_by_close)
ends <- tab(d,"state",states,"First-spell end")
terms <- tab(ret,"next_group",nexts,"Next term among returners")

# Pay is compared within the SAME returning men. Also provide separate
# available-case means and Ns so missing first/next pay is visible.
pay_summary <- function(q) {
  paired <- is.finite(q$wage) & is.finite(q$next_wage)
  tibble(first_wage_n=sum(is.finite(q$wage)),mean_first_wage=avg(q$wage),
    next_wage_n=sum(is.finite(q$next_wage)),mean_next_wage=avg(q$next_wage),
    paired_n=sum(paired),paired_first=avg(q$wage[paired]),paired_next=avg(q$next_wage[paired]),
    mean_paired_change=avg(q$next_wage[paired]-q$wage[paired]))
}
by_term <- bind_rows(lapply(seq_len(nrow(terms)),function(i) {
  ix <- ret$group==terms$group[i] & ret$next_group==terms$category[i]
  pay_summary(ret[ix,,drop=FALSE])
}))
terms <- bind_cols(terms,by_term)
pay <- bind_rows(lapply(groups,function(g) {
  q <- ret[ret$group==g,,drop=FALSE]; total <- sum(d$group==g)
  bind_cols(tibble(panel="Any later dated spell",group=g,category="All returners",
                   n=nrow(q),denominator=total,share=if(total) nrow(q)/total else NA_real_),
            pay_summary(q))
}))
z <- bind_rows(ends,terms,pay) %>%
  mutate(coverage_end=close_date,endpoint_basis=close_label)
csv(z,"18_paths")

# Tables: groups on rows. Print counts and shares together to show the size
# of the two-year pooled group and sparse cells without hiding zero counts.
body_for <- function(t,levs) {
  body <- data.frame(Group=groups)
  totals <- t[match(groups,t$group),]
  body$N <- totals$denominator
  for(j in seq_along(levs)) {
    a <- t[t$category==levs[j],]; a <- a[match(groups,a$group),]
    body[[paste0("v",j)]] <- paste0(a$n," (",fmt(100*a$share,1),")")
  }
  body
}
state_heads <- c("Dismissed early","Deserted early","Either later","Voluntary","Retrenched",
                 "Medical/death/transfer","Expired, return","Expired, no return","Other","Serving")
blocks <- list(1:3,4:6,7:10)
for(i in seq_along(blocks)) {
  idx <- blocks[[i]]
  tex("18_paths",paste("Recorded first-spell end states, panel",i),
      c("Group","N",state_heads[idx]),body_for(ends,states[idx]),
      c(sprintf("First dated entries, June 1902 through December 1903: %d entrants. Two-year entrants are pooled across status. Entries are counts (percent of all entrants in the row), partitioned across the end-state panels.",nrow(d)),
        paste0("Early includes day 180. Serving requires evidence that first-spell service extends beyond ",close_date,
               " (",close_label,"); a missing discharge is not evidence of continued service. Unknown cause, unresolved timing and inconsistent records remain in Other.")),
      append=i>1L)
}
tex("18_paths","Next recorded term among returners",c("Group","Returners","1y","2y","3y",
    "Other term","Unknown"),body_for(terms,nexts),
    sprintf("Among %d entrants with a strictly later dated entry by %s. Entries are counts (percent of returners); the next dated term can be unrecorded.",nrow(ret),close_date),append=TRUE)
tex("18_paths","Daily pay on first and next engagement among returners",
    c("Group","Returners","First","N","Next","N","Paired gap","Pairs"),
    transmute(pay,group,n,first=fmt(mean_first_wage,2),first_wage_n,
              second=fmt(mean_next_wage,2),next_wage_n,change=fmt(mean_paired_change,2),paired_n),
    sprintf("Daily shillings. First and next means use available wages among returners. The paired gap is next minus first for the %d men with both wages, not the difference between two available-case means.",sum(pay$paired_n)),append=TRUE)
say("First entrants=",nrow(d),"; two-year entrants=",sum(d$contract_years==2),
    "; returners by cutoff=",nrow(ret),"; paired wages=",sum(pay$paired_n),
    "; positive evidence of ongoing first spell=",sum(d$active),
    "; other/unclassified=",sum(d$state==states[9]),"; timing conflicts=",sum(d$conflict))
