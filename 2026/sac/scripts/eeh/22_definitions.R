source("10_setup.R")

# These functions are also used directly by 23. No cached estimates are inputs.
analysis_view <- function(s,k) {
  stopifnot(k %in% names(defs))
  f <- s[[defs[[k]]]]
  s %>% mutate(afr=f,peak=peak_month(enlist_ym),
    one=if_else(contract_years %in% 1:3,as.numeric(contract_years==1),NA_real_),
    package_s=wage*365.25*contract_years,
    log_package=log(ifelse(package_s>0,package_s,NA_real_)))
}
contract_sample <- function(s) filter(s,ym_ok(enlist_ym),is.finite(contract_years))
window_levels <- c("Through May 1902","Jul-Sep 1902","Other post-treaty 1902","1903","1904-07")
window_name <- function(d) case_when(
  d$date_enlist<as.Date("1902-06-01")~window_levels[1],d$peak~window_levels[2],
  d$enlist_ym>="1902-06"&d$enlist_ym<="1902-12"~window_levels[3],
  d$enlist_year==1903~window_levels[4],d$enlist_year %in% 1904:1907~window_levels[5],
  TRUE~NA_character_)
design_keys <- list(Month="enlist_ym",Week="week",Day="date_enlist",
  `Month and place`=c("enlist_ym","signed_std"),`Week and place`=c("week","signed_std"),
  `Day and place`=c("date_enlist","signed_std"))
make_cells <- function(d,keys) {
  keep <- complete.cases(d[,keys,drop=FALSE])
  q <- d %>% group_by(across(all_of(keys))) %>% mutate(cid=cur_group_id()) %>% ungroup()
  q$cid[!keep] <- NA_integer_; q
}
peak_partition <- function(s) {
  labels <- c("B Afrikaner","DRC, southern origin, not B","Other southern origin",
              "Other southern recruitment","Other overseas recruitment","Other unresolved channel")
  terms <- c("1","2","3","Other term","Missing term")
  q <- filter(s,peak_month(enlist_ym)) %>% mutate(
    grp=case_when(afr_j==1L~labels[1],drc & southern %in% TRUE~labels[2],
      southern %in% TRUE~labels[3],recruit_area=="Southern Africa"~labels[4],
      recruit_area=="Overseas"~labels[5],TRUE~labels[6]),
    term_bin=case_when(is.na(contract_years)~terms[5],contract_years %in% 1:3~
      as.character(contract_years),TRUE~terms[4]))
  sk <- expand.grid(grp=labels,term_bin=terms,stringsAsFactors=FALSE)
  t <- q %>% group_by(grp,term_bin) %>% summarise(spells=n(),
    pay_known=sum(is.finite(wage)),at_4s=sum(abs(wage-4)<1e-8,na.rm=TRUE),.groups="drop")
  t <- left_join(sk,t,by=c("grp","term_bin")) %>%
    mutate(across(c(spells,pay_known,at_4s),~coalesce(.x,0L))) %>%
    group_by(grp) %>% mutate(total=sum(spells),share=spells/na_if(total,0L)) %>% ungroup()
  stopifnot(sum(t$spells)==nrow(q)); t
}
core_results <- function(s,extended=FALSE) {
  h <- contract_sample(s)
  add <- function(z,block,spec,outcome,unit,period="All",target="All classified") {
    mutate(z,block=block,spec=spec,outcome=outcome,unit=unit,period=period,target=target,.before=1)
  }
  r <- list(add(plain_gap(h,"contract_years"),"Headline","Month FE","Term","years"))
  for(k in names(design_keys)) {
    q <- mixed_only(make_cells(h,design_keys[[k]]),"cid")
    r[[length(r)+1L]] <- add(plain_gap(q,"contract_years","cid"),"Design",k,"Term","years")
  }
  r[[length(r)+1L]] <- add(plain_gap(q,"contract_years"),"Design",
                            "Month on day/place support","Term","years")
  win <- window_name(h)
  for(w in window_levels) r[[length(r)+1L]] <- add(
    plain_gap(h[win %in% w,],"contract_years"),"Timing","Month FE","Term","years",w)
  outcomes <- c(one="probability",wage="shillings/day",lwage="log points",
                package_s="shillings",log_package="log points")
  for(v in names(outcomes)) r[[length(r)+1L]] <- add(
    plain_gap(h,v),"Package","Month FE",v,unname(outcomes[v]))
  r[[length(r)+1L]] <- add(plain_gap(make_cells(h,c("enlist_ym","contract_years")),"wage","cid"),
                            "Package","Month by term FE","wage","shillings/day")
  pools <- list("Southern origin"=h$southern %in% TRUE,
                "Southern recruitment"=h$recruit_area=="Southern Africa",
                "Overseas recruitment"=h$recruit_area=="Overseas")
  if(extended) pools <- c(list("All others"=rep(TRUE,nrow(h)),
      "Either southern criterion"=h$southern %in% TRUE | h$recruit_area=="Southern Africa"),pools)
  periods <- list(All=rep(TRUE,nrow(h)),`Jul-Sep 1902`=h$peak,`Other months`=!h$peak)
  targets <- list("All classified"=rep(TRUE,nrow(h)),"Southern-origin classified"=h$southern %in% TRUE)
  for(k in names(pools)) for(w in names(periods)) for(a in names(targets)) {
    keep <- periods[[w]] & ((h$afr==1L & targets[[a]]) | (h$afr==0L & pools[[k]]))
    for(v in c("contract_years","one","wage")) {
      d <- h[keep & is.finite(h[[v]]),]
      m <- mixed_only(d,"enlist_ym")
      rr <- plain_gap(d,v)
      # Compute explicitly outside any result data mask.
      rr$other_peak <- sum(d$afr==0L & d$peak)
      rr$mixed_other_peak <- sum(m$afr==0L & m$peak)
      r[[length(r)+1L]] <- add(rr,"Local",k,v,switch(v,contract_years="years",
        one="probability",wage="shillings/day"),w,a)
    }
  }
  bind_rows(r)
}
if(sys.nframe()==0L) {
  say <- start_run("22_definitions")
  s <- load_sac(FALSE,say)
  models <- bind_rows(lapply(names(defs),function(k) {
    say("Fitting definition ",k)
    core_results(analysis_view(s,k)) %>% mutate(definition=k,.before=1)
  }))
  q <- filter(models,block=="Headline",definition=="A")
  stopifnot(nrow(q)==1L,abs(q$estimate+0.855265725)<1e-6)
  peak <- peak_partition(s)
  csv(bind_rows(mutate(models,record="Model"),
                mutate(peak,record="Peak counts",definition="B"),
                mutate(definition_counts(s),record="Classification")),"22_definitions")
  # One appendix .tex file, split into short panels so it can paginate.
  printed <- FALSE
  for(bl in unique(models$block)) for(v in unique(models$outcome[models$block==bl])) {
    t <- filter(models,block==bl,outcome==v)
    for(a in unique(t$target)) {
      u <- filter(t,target==a)
      b <- distinct(u,spec,period)
      for(k in names(defs)) {
        x <- filter(u,definition==k)
        stopifnot(!anyDuplicated(x[c("spec","period")]))
        x <- left_join(b[,c("spec","period")],x,by=c("spec","period"))
        b[[k]] <- paste0(fmt(x$estimate)," [",fmt(x$se),"]; ",fmt(x$att))
      }
      tex("22_definitions",paste(bl,v,a,sep=": "),c("Comparison","Period","A","B","C"),b,
        c(paste0("Entries: FE gap [CR2 month-clustered SE]; treated-count-weighted gap. Outcome unit: ",u$unit[1],"."),
          "A is the original reviewed definition. B adds the author's judgmental review. C additionally includes DRC and southern origin on the same spell. Positive decisions propagate only within verified identities. Support is recomputed in each column; df, p, counts and support are in the CSV."),printed)
      printed <- TRUE
    }
  }
  b <- data.frame(Group=unique(peak$grp))
  for(v in unique(peak$term_bin)) {
    x <- filter(peak,term_bin==v); b[[v]] <- x$spells[match(b$Group,x$grp)]
  }
  tex("22_definitions","Peak-quarter spell counts under B",names(b),b,
    sprintf("All %d July-September 1902 spells. Rows form a partition. The DRC/southern-origin comparison row precedes the other local categories.",sum(peak$spells)),TRUE)
  say("Models=",nrow(models),"; peak spells=",sum(peak$spells))
}
