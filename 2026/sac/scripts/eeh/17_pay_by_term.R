source("10_setup.R")
say <- start_run("17_pay_by_term")
s <- load_sac(FALSE,say)
d <- s %>% filter(enlist_ym %in% c("1902-07","1902-08"),is.finite(contract_years))

# Keep the unbinned empirical modal schedule from 10. The .25-shilling
# bins are for drawing points only. R round uses ties to even.
cells <- d %>% group_by(enlist_ym,contract_years) %>% summarise(
  spells=n(),wage_n=sum(is.finite(wage)),n_schedule=n_distinct(schedule_rate,na.rm=FALSE),
  schedule_rate=first(schedule_rate),recheck=mode_rate(wage),.groups="drop")
stopifnot(all(cells$n_schedule==1L),
          isTRUE(all.equal(cells$schedule_rate,cells$recheck,check.attributes=FALSE)))
cells <- select(cells,-n_schedule,-recheck)
dots <- d %>% filter(is.finite(wage)) %>% mutate(wage_bin=round(4*wage)/4) %>%
  count(enlist_ym,contract_years,wage_bin,afr,name="n") %>%
  left_join(cells,by=c("enlist_ym","contract_years")) %>%
  arrange(enlist_ym,contract_years,afr,wage_bin)
stopifnot(sum(dots$n)==sum(cells$wage_n))
csv(dots,"17_pay_by_term")
csv(cells,"17_pay_schedule")
q <- d %>% group_by(enlist_ym,contract_years,afr) %>% summarise(
  spells=n(),pay_n=sum(is.finite(wage)),mean_wage=avg(wage),.groups="drop") %>%
  left_join(select(cells,enlist_ym,contract_years,schedule_rate),
            by=c("enlist_ym","contract_years"))
tex("17_pay_by_term","Daily pay in the peak intake",
    c("Month","Years","Afr.","Spells","Pay N","Mean pay","Modal rate"),
    transmute(q,enlist_ym,contract_years,afr,spells,pay_n,pay=fmt(mean_wage,2),
              rate=fmt(schedule_rate,2)),
    sprintf("Of %d observed-term spells, %d have daily pay. Means use the recorded daily wage in shillings. The reference is the unique modal rate at two decimals across both groups in the month and term, not a statutory tariff. Only the figure bins wages to the nearest quarter shilling.",nrow(d),sum(cells$wage_n)))
say("Figure cells=",nrow(dots),"; spells with pay=",sum(dots$n),
    "; month/term cells without a unique observed modal rate=",sum(!is.finite(cells$schedule_rate)))
