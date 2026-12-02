source("10_setup.R")
say <- start_run("21_two_year_terms")
s <- load_sac(FALSE,say)
per <- c("To May 1902","Jun-Dec 1902","1903","1904 onward","Undated")
ord <- c("First dated spell","Later date, verified person",
         "Additional record on first date","Undated; order unknown")
two <- filter(s,contract_years==2) %>% mutate(
  period=case_when(is.na(date_enlist)~per[5],date_enlist<as.Date("1902-06-01")~per[1],
    date_enlist<as.Date("1903-01-01")~per[2],date_enlist<as.Date("1904-01-01")~per[3],
    TRUE~per[4]),
  order_class=case_when(is.na(date_enlist)~ord[4],first~ord[1],
    verified & date_order>1L~ord[2],date_order==1L & !first~ord[3],
    TRUE~NA_character_))
stopifnot(!anyNA(two$order_class),all(two$verified[two$order_class==ord[2]]))
grid <- expand.grid(period=per,order_class=ord,afr=0:1,stringsAsFactors=FALSE)
counts <- two %>% group_by(period,order_class,afr) %>% summarise(
  spells=n(),persons=n_distinct(person),unverified_repeat_spells=sum(unresolved_repeat),
  .groups="drop")
counts <- left_join(grid,counts,by=c("period","order_class","afr")) %>%
  mutate(across(c(spells,persons,unverified_repeat_spells),~coalesce(.x,0L))) %>%
  group_by(period,afr) %>% mutate(period_group_spells=sum(spells),
    share=spells/na_if(period_group_spells,0L)) %>% ungroup()
stopifnot(sum(counts$spells)==nrow(two))
csv(counts,"21_two_year_order")
allp <- counts %>% group_by(period,order_class) %>% summarise(n=sum(spells),.groups="drop")
body <- data.frame(Period=per)
for(j in seq_along(ord)) {
  t <- filter(allp,order_class==ord[j]); body[[paste0("c",j)]] <- t$n[match(per,t$period)]
}
body$Total <- rowSums(body[,-1,drop=FALSE])
tex("21_two_year_order","Where two-year terms enter the recorded sequence",
    c("Period","First","Later verified","Same first date","Undated","Total"),body,
    c(sprintf("All %d two-year spells are accounted for, including %d undated spells. Period is the enlistment date of the two-year spell, not the first spell.",nrow(two),sum(is.na(two$date_enlist))),
      "Order uses all dated records before filtering by term. Unverified repeats are treated as separate persons in the first-spell convention. A later date for a verified person documents a later recorded engagement, not necessarily signing the printed re-engagement clause."))
post <- filter(two,!is.na(date_enlist),date_enlist>=as.Date("1902-06-01"))
say("Post-May 1902 two-year spells=",nrow(post),"; first=",sum(post$first),
    "; strictly later verified=",sum(post$order_class==ord[2]),"; same-first-date extras=",
    sum(post$order_class==ord[3]),". In the narrower 18 cohort: first=",
    sum(post$first & post$date_enlist<as.Date("1904-01-01")),".")

# Supplement to 18. Same first-spell cohort, sequencing and service cutoff.
# Recompute from spells; do not take differences of published group means.
arg <- Sys.getenv("SAC_EXIT_CLOSE","")
close_date <- if(nzchar(arg)) as.Date(arg,format="%Y-%m-%d") else
  max(c(s$date_enlist,as.Date(s$date_discharge)),na.rm=TRUE)
if(!is.finite(as.numeric(close_date)) || close_date<as.Date("1903-12-31"))
  stop("Invalid exit coverage endpoint for the 18 cohort")
cohort <- filter(s,first,date_enlist>=as.Date("1902-06-01"),
                 date_enlist<as.Date("1904-01-01"),contract_years %in% 1:3)
stopifnot(!anyDuplicated(cohort$person),
          all(cohort$later==!is.na(cohort$next_entry_date)))
ret <- filter(cohort,!is.na(next_entry_date),next_entry_date<=close_date)
# Use native wage values, not quarter-shilling figure bins. The mode itself
# is the unique mode at two decimals for the NEXT term and NEXT month over
# all spells (10/17 convention), not a rate for the first spell. Ties -> NA.
hit3d <- function(delta) abs(delta-0.25)<=1e-8
ratio <- function(x,n) if(n>0L) x/n else NA_real_
payrow <- function(q,nfirst,label,term) {
  pair <- is.finite(q$wage) & is.finite(q$next_wage)
  mode_ok <- is.finite(q$next_schedule) & is.finite(q$next_wage)
  both <- pair & mode_ok
  change <- q$next_wage-q$wage
  vs_mode <- q$next_wage-q$next_schedule
  a <- sum(hit3d(change[pair])); b <- sum(hit3d(vs_mode[mode_ok]))
  u <- sum(hit3d(change[both]) | hit3d(vs_mode[both]))
  tibble(group=label,first_term=term,first_entrants=nfirst,returners=nrow(q),
    paired_n=sum(pair),paired_mean_first=avg(q$wage[pair]),
    paired_mean_next=avg(q$next_wage[pair]),mean_next_minus_first=avg(change[pair]),
    first_plus_3d_n=a,first_plus_3d_share=ratio(a,sum(pair)),
    next_mode_comparable_n=sum(mode_ok),mean_next_minus_next_mode=avg(vs_mode[mode_ok]),
    mode_plus_3d_n=b,mode_plus_3d_share=ratio(b,sum(mode_ok)),
    both_comparable_n=sum(both),either_plus_3d_n=u,either_plus_3d_share=ratio(u,sum(both)),
    coverage_end=close_date)
}
pay <- bind_rows(lapply(0:1,function(g) bind_rows(lapply(1:3,function(t) {
  idx <- cohort$afr==g & cohort$contract_years==t
  q <- ret[ret$afr==g & ret$contract_years==t,,drop=FALSE]
  payrow(q,sum(idx),if(g==1L) "Afrikaner" else "Other",t)
}))))
stopifnot(sum(pay$first_entrants)==nrow(cohort),sum(pay$returners)==nrow(ret))
# Keep the pooled two-year check explicitly labelled; not an additional group
# to sum with the six mutually exclusive group x term rows.
pool <- payrow(filter(ret,contract_years==2),sum(cohort$contract_years==2),"Both groups",2)
pay <- bind_rows(mutate(pay,partition="By status and first term"),
                 mutate(pool,partition="Pooled two-year check"))
csv(pay,"21_18_returner_premiums")
tex("21_18_returner_premiums","Pay at the next dated engagement",
    c("Group","First term","Returners","Pairs","Mean change","First +3d (%)",
      "Mode N","Mode +3d (%)"),
    transmute(pay,group,first_term,returners,paired_n,change=fmt(mean_next_minus_first,3),
      f=fmt(100*first_plus_3d_share,1),next_mode_comparable_n,m=fmt(100*mode_plus_3d_share,1)),
    c(sprintf("Of %d first entrants in June 1902--December 1903, %d have a later dated record by %s. The last row repeats the two-year group pooled, for comparison with the paths exhibit.",nrow(cohort),nrow(ret),close_date),
      "Change is next minus first daily wage in shillings among paired wages. First +3d compares with each man's first wage; Mode +3d compares with the empirical mode in his next month and term. Each share uses its own comparable denominator. The CSV also reports the union on the intersection of the two comparable samples.",
      "The modal rate includes returners themselves and may already incorporate extra pay. Neither exact agreement nor disagreement identifies application of the printed clause."))
say("18 supplement: entrants=",nrow(cohort),"; returners=",nrow(ret),
    "; wage pairs=",sum(is.finite(ret$wage)&is.finite(ret$next_wage)),
    "; next-mode comparisons=",sum(is.finite(ret$next_wage)&is.finite(ret$next_schedule)),
    "; endpoint=",as.character(close_date),".")
