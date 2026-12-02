source("10_setup.R")
say <- start_run("13_campaign_service")
s <- load_sac(TRUE,say)
a <- s %>% filter(first,date_enlist>=as.Date("1902-06-01"),contract_years %in% 1:3,
                  ym_ok(enlist_ym)) %>% mutate(one=as.integer(contract_years==1))
coverage <- bind_rows(lapply(c("served_army_raw","war_service"),function(v) {
  a %>% group_by(afr,contract_years) %>% summarise(n=n(),linked_n=sum(linked),
    observed=sum(!is.na(.data[[v]])),yes=sum(.data[[v]]==1,na.rm=TRUE),
    no=sum(.data[[v]]==0,na.rm=TRUE),missing=n-observed,
    missing_share=missing/n,yes_share_all=yes/n,
    yes_share_answered=ifelse(observed>0,yes/observed,NA_real_),.groups="drop") %>%
    mutate(field=v,.before=1)
}))
csv(coverage,"13_coverage_by_term")
run <- function(v) {
  t <- mutate(a,service=.data[[v]],missing_service=as.integer(is.na(service)))
  # fe_fit checks residual variation within month and rank, then calculates
  # coefficient-specific informative months. Every requested model gets a row.
  fit <- function(q,label,rhs,terms,y="one") fe_fit(q,y,rhs,terms) %>%
    mutate(field=v,model=label,outcome=y,.before=1)
  obs <- filter(t,!is.na(service))
  z <- bind_rows(
    fit(obs,"All; interaction","service * afr",c("service","afr","service:afr")),
    fit(filter(obs,afr==1L),"Afrikaners","service","service"),
    fit(filter(obs,service==1L),"Reported service","afr","afr"),
    fit(filter(obs,service==0L),"Reported no service","afr","afr"),
    fit(filter(t,afr==1L),"Missing service, Afrikaners","one","one","missing_service"),
    fit(filter(t,afr==0L),"Missing service, others","one","one","missing_service"))
  z
}
z <- bind_rows(run("served_army_raw"),run("war_service"))
csv(z,"13_models")
for(v in unique(z$field)) {
  q <- filter(z,field==v); cvr <- filter(coverage,field==v)
  body <- transmute(q,Model=model,Term=term,Estimate=fmt(estimate),SE=fmt(se),
                    df=fmt(df,1),p=fmt(p),N=n,Afr=afr_n)
  tex("13_campaign_service",paste("One-year engagements:",if(v=="war_service")
    "campaign service" else "previous army service"),names(body),body,
    c(sprintf("From June 1902, %d of %d canonical first entrants have a classifiable answer. In the interaction model, the service main effect is for other entrants; the Afrikaner main effect is at service zero.",sum(cvr$observed),sum(cvr$n)),
      "OLS with month indicators; CR2 by month with Satterthwaite df. Estimates are probability differences. The last two rows instead regress missingness on the one-year indicator within group. Empty estimates indicate no estimable comparison; see CSV status and informative-month counts.",
      "Neither reported army service nor a campaign date establishes more than six months of field service."),
    append=v!=unique(z$field)[1])
  say(v,": answers ",sum(cvr$observed),"/",sum(cvr$n),"; one-year entrants with answers ",
      sum(cvr$observed[cvr$contract_years==1]),"; model terms with usable inference ",
      sum(q$status=="ok"),"/",nrow(q))
}
tex("13_recording","Service recording by group and signed term",
    c("Source","Afr.","Years","All","Yes","No","Unknown","Unknown (%)"),
    transmute(coverage,Source=ifelse(field=="war_service","Campaign","Army"),
              afr,contract_years,n,yes,no,missing,share=fmt(100*missing_share,1)),
    sprintf("Denominator: %d dated first entrants with a canonical term from June 1902. Unlinked or unclassifiable replies are unknown, not negative.",nrow(a)))
