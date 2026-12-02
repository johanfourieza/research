source("22_definitions.R")
suppressPackageStartupMessages(library(survival))
say <- start_run("23_final_exhibits")
tic <- proc.time()[["elapsed"]]

# Stage fresh outputs; do not combine newly generated facts with stale CSVs.
stage <- tempfile("sac_final_")
for(v in c("csv","tables")) dir.create(file.path(stage,v),recursive=TRUE)
render <- tex
environment(render) <- list2env(list(out=stage),parent=environment(tex))
book <- new.env(parent=emptyenv())
save_tab <- function(name,d) {
  stopifnot(is.data.frame(d),!any(names(d) %in% c("id","row","person","cid","place_key",
    "surname","names_orig","signed_at","where_recruited","discharge_cause_orig")))
  if(exists(name,book,inherits=FALSE)) stop("Duplicate final exhibit: ",name)
  assign(name,as_tibble(d),book)
  write_csv(d,file.path(stage,"csv",paste0("final_",name,".csv")),na="")
}
table_out <- function(name,caption,heads,body,notes,append=FALSE)
  render(paste0("final_",name),caption,heads,body,notes,append)
s0 <- load_sac(TRUE,say)
dc <- definition_counts(s0); save_tab("definitions",dc)
s <- analysis_view(s0,"B"); stopifnot(identical(s$afr,s$afr_j))
h <- contract_sample(s)
samples <- list()
sample_add <- function(label,d) {
  samples[[length(samples)+1L]] <<- tibble(sample=label,n=nrow(d),afr_n=sum(d$afr))
}
sample_add("Register",s); sample_add("Dated first entrants",filter(s,first))
sample_add("Contract and month",h)
core <- core_results(s,extended=TRUE)
for(bl in unique(core$block)) {
  name <- switch(bl,Headline="contract",Design="ladder",Timing="timing",
                 Package="package",Local="local")
  z <- filter(core,block==bl)
  save_tab(name,z)
  labels <- paste(z$block,z$spec,z$outcome,z$period,z$target,sep=" / ")
  samples[[length(samples)+1L]] <- tibble(sample=labels,n=z$n,afr_n=z$afr_n)
  if(bl!="Headline") {
    printed <- FALSE
    for(a in unique(z$target)) for(v in unique(z$outcome[z$target==a])) {
      q <- filter(z,target==a,outcome==v)
      b <- transmute(q,spec,period,FE=fmt(estimate),SE=fmt(se),p=fmt(p),
                     ATT=fmt(att),N=n,Afr=afr_n,mixed=mixed_cells)
      table_out(name,paste(bl,v,a,sep=": "),names(b),b,
        c(paste0("Definition B. Gap unit: ",q$unit[1],". Mixed counts comparison cells. FE weights use within-cell status variation; ATT weights use B counts. Intervals and df in CSV use CR2 clustered by enlistment month."),
          switch(bl,Local="Other-recruit pools overlap. Recruitment is where recruited, not where signed. The peak period has at most three clusters.",
                 Design="Places are standardised signing places. The restricted month row uses the same spells as day by place.",
                 Timing="Other post-treaty 1902 is June and October-December; wartime includes January-May 1902.",
                 Package="Value is daily wage times 365.25 times stated years, not realised earnings. The one-year LPM uses canonical terms.")),printed)
      printed <- TRUE
    }
  }
}
peak <- peak_partition(s); save_tab("peak_terms",peak)
wide_counts <- function(d,g,categ,val) {
  rows <- unique(d[[g]]); b <- data.frame(Group=rows)
  for(v in unique(d[[categ]])) {
    t <- d[d[[categ]]==v,]; b[[v]] <- t[[val]][match(rows,t[[g]])]
  }
  b
}
b <- wide_counts(peak,"grp","term_bin","spells")
table_out("peak_terms","Peak-quarter groups and signed terms",names(b),b,
  sprintf("Counts partition %d spells, including unrecorded terms. The separate DRC row requires southern origin and exclusion under B.",sum(peak$spells)))

# Same restricted Webb bootstrap-t as 02, including cluster order, null,
# CR1 studentisation, plus-one correction and chunked draws.
wild <- function(d,reps=99999L) {
  g <- factor(d$enlist_ym); G <- nlevels(g); n <- nrow(d)
  x <- d$afr-ave(d$afr,g); y <- d$contract_years-ave(d$contract_years,g)
  xx <- sum(x^2); U <- as.numeric(rowsum(x*y,g,reorder=FALSE))
  V <- as.numeric(rowsum(x^2,g,reorder=FALSE)); b <- sum(U)/xx
  c1 <- G/(G-1)*(n-1)/(n-G-1)
  se <- sqrt(c1*sum((U-b*V)^2))/xx; t0 <- b/se
  weights <- c(-sqrt(1.5),-1,-sqrt(.5),sqrt(.5),1,sqrt(1.5))
  set.seed(seed); hit <- 0L; done <- 0L
  time <- system.time(while(done<reps) {
    k <- min(5000L,reps-done)
    W <- matrix(sample(weights,G*k,replace=TRUE),nrow=G)
    bs <- as.numeric(crossprod(U,W))/xx
    us <- sweep(W,1,U,"*")-outer(V,bs)
    ts <- bs/(sqrt(c1*colSums(us^2))/xx)
    if(any(!is.finite(ts))) stop("Nonfinite bootstrap draw")
    hit <- hit+sum(abs(ts)>=abs(t0)); done <- done+k
  })
  p <- (hit+1)/(reps+1)
  tibble(estimate=b,cr1_se=se,t_observed=t0,wild_p=p,mc_se=sqrt(p*(1-p)/(reps+1)),
    reps=reps,exceedances=hit,seed=seed,elapsed_seconds=unname(time["elapsed"]),n=n,
    afr_n=sum(d$afr),months=G,unit="years")
}
wb <- wild(h); headline <- filter(core,block=="Headline")
stopifnot(abs(wb$estimate-headline$estimate)<1e-8)
save_tab("wild",wb)
say("Webb bootstrap: ",wb$reps," draws, seed=",wb$seed,", elapsed seconds=",wb$elapsed_seconds)
table_out("contract","Contract term within enlistment month",
  c("Gap (years)","CR2 SE","df","CR2 p","Webb p","ATT","N"),
  transmute(headline,b=fmt(estimate),s=fmt(se),d=fmt(df,1),p=fmt(p),
            w=fmt(wb$wild_p),a=fmt(att),n),
  sprintf("B identifies %d spells in this sample. %d months identify the FE gap. The restricted bootstrap uses %d Webb draws with CR1 studentisation, not a bootstrap SE.",headline$afr_n,headline$mixed_cells,wb$reps))
menu <- mixed_only(filter(h,contract_years %in% 1:3),"enlist_ym")
sample_add("Canonical menu on mixed support",menu)
mn <- bind_rows(lapply(1:3,function(j) {
  t <- menu %>% group_by(enlist_ym) %>% summarise(
    a=sum(afr==1),p1=mean(contract_years[afr==1]==j),p0=mean(contract_years[afr==0]==j),
    .groups="drop")
  tibble(years=j,other_prob=weighted.mean(t$p0,t$a),afr_prob=weighted.mean(t$p1,t$a),
    difference=weighted.mean(t$p1-t$p0,t$a),mixed_months=nrow(t),n=nrow(menu),
    afr_n=sum(menu$afr),unit="probability")
}))
stopifnot(abs(sum(mn$afr_prob)-1)<1e-9,abs(sum(mn$other_prob)-1)<1e-9)
save_tab("menu",mn)
table_out("menu","Signed term in mixed months",c("Years","Other (%)","B (%)","Difference (pp)"),
  transmute(mn,years,o=fmt(100*other_prob,1),a=fmt(100*afr_prob,1),d=fmt(100*difference,1)),
  sprintf("Canonical terms among %d spells; both groups standardised to the B distribution over %d mixed months.",nrow(menu),mn$mixed_months[1]))

# LOMO: point estimates and original conventional CR1 inference.
cc <- cell_contrasts(h,"contract_years","enlist_ym")
lo <- bind_rows(lapply(as.character(cc$cell),function(omit) {
  q <- filter(h,enlist_ym!=omit)
  fe_fit(q,"contract_years",method="CR1") %>% mutate(omitted_month=omit,
    omitted_afr=sum(h$afr[h$enlist_ym==omit]),headline=wb$estimate,unit="years",.before=1)
}))
save_tab("leave_one_month_out",lo)
table_out("leave_one_month_out","Leave-one-mixed-month-out checks",
  c("Months omitted in turn","Minimum","Maximum","Maximum absolute change"),
  data.frame(n=nrow(lo),low=fmt(min(lo$estimate)),high=fmt(max(lo$estimate)),
             change=fmt(max(abs(lo$estimate-wb$estimate)))),
  "Each row in the figure CSV drops one entire mixed month from the full contract sample.")

quarter <- function(x) {
  y <- format(x,"%Y"); m <- as.integer(format(x,"%m"))
  as.Date(ifelse(is.na(x),NA_character_,sprintf("%s-%02d-01",y,1L+3L*((m-1L)%/%3L))))
}
starts <- seq(as.Date("1902-07-01"),as.Date("1906-10-01"),by="3 months")
quarters <- bind_rows(lapply(seq_along(starts),function(i) {
  q <- h[quarter(h$date_enlist)==starts[i],]
  plain_gap(q,"contract_years") %>% mutate(quarter_start=starts[i],unit="years",.before=1)
})) %>% filter(mixed_cells>0)
save_tab("quarter_gaps",quarters)
f <- filter(s,first,contract_years %in% 1:3)
chrono <- function(d,dates,st,kind) {
  tab <- count(mutate(d,period_start=as.character(dates)),period_start,afr,contract_years,
               name="entrants")
  grid <- expand.grid(period_start=as.character(st),afr=0:1,contract_years=1:3,
                      stringsAsFactors=FALSE)
  q <- left_join(grid,tab,by=c("period_start","afr","contract_years")) %>%
    mutate(entrants=coalesce(entrants,0L),frequency=kind)
  stopifnot(sum(q$entrants)==nrow(d)); q
}
qdates <- quarter(f$date_enlist)
mf <- filter(f,jundec(date_enlist))
save_tab("chronology",bind_rows(chrono(f,qdates,seq(min(qdates),max(qdates),by="3 months"),"Quarter"),
  chrono(mf,format(mf$date_enlist,"%Y-%m-01"),seq(as.Date("1902-06-01"),as.Date("1902-12-01"),by="month"),"Month")))

# Reuse the audited computations, not existing output files. Each module gets
# a private environment; its initial source("10_setup.R") is already satisfied.
# Its analysis flag and all output functions are supplied here.
module <- function(filename) {
  e <- new.env(parent=environment(module))
  e$source <- function(file,...) {
    if(!identical(file,"10_setup.R")) stop("Unexpected nested module source")
    invisible(NULL)
  }
  e$load_sac <- function(original=FALSE,say=message) {
    q <- s
    # For profile place denominators, exclude standardised non-places.
    if(filename=="12_one_year_men.R") q$place_key <- q$signed_std
    q
  }
  e$start_run <- function(tag) { say("Final B module: ",tag); say }
  e$csv <- function(d,name) save_tab(sub("^[0-9]+_","",name),d)
  e$tex <- function(file,caption,heads,body,notes,append=FALSE) {
    if(filename=="12_one_year_men.R")
      notes <- c(notes,"Signing geography is not recruitment geography. See the supplementary region/channel rows for the exhaustive mapped categories.")
    table_out(sub("^[0-9]+_","",file),caption,heads,body,c("Definition B.",notes),append)
  }
  sys.source(filename,envir=e)
}
for(file in c("12_one_year_men.R","13_campaign_service.R","18_first_spell_paths.R",
              "21_two_year_terms.R")) module(file)
sample_add("One/three-year first-spell profile",filter(f,contract_years %in% c(1,3)))
coh <- filter(f,date_enlist>=as.Date("1902-06-01"),date_enlist<as.Date("1904-01-01"))
sample_add("Paths: first entrants",coh)
end18 <- unique(book$paths$coverage_end)
stopifnot(length(end18)==1L)
sample_add("Paths: observed returners",filter(coh,!is.na(next_entry_date),next_entry_date<=end18))
sample_add("Paths: paired wages",filter(coh,!is.na(next_entry_date),next_entry_date<=end18,
                                         is.finite(wage),is.finite(next_wage)))
pf <- filter(f,contract_years %in% c(1,3))
geog <- bind_rows(lapply(c("signed_region","recruit_area"),function(v)
  pf %>% count(afr,contract_years,category=coalesce(.data[[v]],"Missing or unmapped")) %>%
    group_by(afr,contract_years) %>% mutate(total=sum(n),share=n/total,field=v) %>% ungroup()))
save_tab("profile_geography",geog)
for(i in seq_along(unique(geog$field))) {
  q <- filter(geog,field==unique(geog$field)[i])
  table_out("profile_geography",paste("First-spell profile:",q$field[1]),
    c("B","Term","Category","N","Share (%)"),
    transmute(q,afr,contract_years,category,n,pct=fmt(100*share,1)),
    "Shares use all first entrants in the group and term, including missing values in the denominator.",i>1L)
}

# Excluded-cell accounting starts BEFORE the month/date restriction.
d <- filter(s,is.finite(contract_years))
classes <- c("Mixed","B only, multiple","B singleton","Other only, multiple",
             "Other singleton","Missing key")
profiles <- places <- list()
for(res in c("Month","Day","Day and place")) {
  t <- make_cells(d,design_keys[[res]]) %>% group_by(cid) %>% mutate(cl=case_when(
    is.na(cid)~classes[6],any(afr==1)&any(afr==0)~classes[1],
    afr==1 & n()>1~classes[2],afr==1~classes[3],n()>1~classes[4],TRUE~classes[5])) %>%
    ungroup()
  g <- t %>% group_by(afr,cl) %>% summarise(cells=n_distinct(cid,na.rm=TRUE),spells=n(),
    persons=n_distinct(person),one_n=sum(contract_years==1),two_n=sum(contract_years==2),
    three_n=sum(contract_years==3),other_n=sum(!contract_years %in% 1:3),wage_n=sum(is.finite(wage)),
    mean_pay=avg(wage),dated=sum(!is.na(date_enlist)),peak_n=sum(jundec(date_enlist),na.rm=TRUE),
    .groups="drop")
  grid <- expand.grid(afr=0:1,cl=classes,stringsAsFactors=FALSE)
  g <- left_join(grid,g,by=c("afr","cl")) %>% mutate(across(-c(afr,cl,mean_pay),~coalesce(.x,0L)),
    cells=ifelse(cl==classes[6],NA_integer_,cells)) %>% group_by(afr) %>%
    mutate(total=sum(spells),share=spells/total,one_share=one_n/na_if(spells,0L),
      two_share=two_n/na_if(spells,0L),three_share=three_n/na_if(spells,0L),
      other_share=other_n/na_if(spells,0L),peak_share=peak_n/na_if(dated,0L)) %>% ungroup() %>%
    mutate(resolution=res)
  stopifnot(sum(g$spells)==nrow(d))
  profiles[[res]] <- g
  places[[res]] <- t %>% count(afr,cl,site,name="spells") %>% group_by(afr,cl) %>%
    arrange(desc(spells),site,.by_group=TRUE) %>% slice_head(n=3L) %>% ungroup() %>% mutate(resolution=res)
  table_out("excluded",paste("Contract-spell support:",res),c("B","Class","Cells","Spells","Persons","Share (%)"),
    transmute(g,afr,cl,c=fmt(cells,0),spells,persons,pct=fmt(100*share,1)),
    sprintf("Denominator is all %d observed-term spells, split by B status. A missing key is not a cell. Multiple spells in a cell need not be distinct persons.",nrow(d)),res!="Month")
}
save_tab("excluded",bind_rows(profiles)); save_tab("excluded_places",bind_rows(places))
episodes <- t %>% filter(cl %in% classes[c(2,4)]) %>% group_by(cid,date_enlist,site,afr) %>%
  summarise(spells=n(),one_n=sum(contract_years==1),two_n=sum(contract_years==2),
            three_n=sum(contract_years==3),other_n=sum(!contract_years %in% 1:3),.groups="drop") %>%
  arrange(afr,desc(spells),date_enlist,site) %>% group_by(afr) %>% slice_head(n=20) %>%
  ungroup() %>% select(-cid)
save_tab("single_group_episodes",episodes)

# 04: identical log-wage sample throughout, CR1/HC1 by month. Final row
# has month by term but DOES NOT retain title as an additional control.
pay <- filter(h,is.finite(lwage),!is.na(title_clean)) %>%
  mutate(m=factor(enlist_ym),title=factor(title_clean),termf=factor(contract_years),
         engagement=interaction(m,termf,drop=TRUE))
sample_add("Fixed log-pay ladder",pay)
payfit <- function(rhs,label) {
  C <- model.matrix(as.formula(paste("~",rhs)),pay)
  x <- lm.fit(C,pay$afr)$residuals
  fit <- lm.fit(cbind(C,afr=pay$afr),pay$lwage)
  n <- nrow(pay); G <- nlevels(pay$m); b <- unname(tail(fit$coefficients,1))
  stopifnot(is.finite(b),sum(x^2)>0)
  se <- sqrt(G/(G-1)*(n-1)/(n-fit$rank)*sum(rowsum(x*fit$residuals,pay$m)^2))/sum(x^2)
  tibble(spec=label,estimate=b,se=se,r_squared=1-sum(fit$residuals^2)/sum((pay$lwage-mean(pay$lwage))^2),
    n=n,afr_n=sum(pay$afr),unit="log points")
}
payz <- bind_rows(payfit("1","None"),payfit("m","Month"),payfit("m+title","Month and title"),
  payfit("m+title+termf","Month, title and term"),payfit("engagement","Month by term"))
save_tab("pay_ladder",payz)
table_out("pay_ladder","Log daily pay and the engagement",c("Conditioning","Gap","SE","R2","N"),
  transmute(payz,spec,b=fmt(estimate),s=fmt(se),r=fmt(r_squared),n),
  sprintf("Fixed sample of %d spells with month, term, title and log wage. Month-clustered HC1 standard errors. The final comparison uses joint month-term cells.",nrow(pay)))
paystats <- function(v) summary(lm(reformulate(v,"lwage"),pay))$r.squared
rates <- filter(s,enlist_year==1902,contract_years %in% 1:3,is.finite(wage)) %>%
  group_by(contract_years) %>% summarise(spells=n(),afr_n=sum(afr),mode=mode_rate(wage),
    share_modal=avg(round(wage,2)==mode),.groups="drop")
save_tab("pay_modes_1902",rates)
big <- pay %>% filter(is.finite(wage)) %>% group_by(engagement) %>%
  summarise(n=n(),rates=n_distinct(round(wage,2)),.groups="drop") %>% filter(n>=20)
ps <- tibble(month_r2=paystats("m"),term_r2=paystats("termf"),engagement_r2=paystats("engagement"),
             large_cells=nrow(big),single_rate_share=avg(big$rates==1))
save_tab("pay_schedule_fit",ps)
module("17_pay_by_term.R")

# Corrected pre-entry characteristics: each outcome defines its own mixed support.
prevars <- c("age","height_cm","weight_kg","married","farmer","belongs_army","served_army_raw",
             "can_ride","can_shoot","can_swim")
pre <- bind_rows(lapply(prevars,function(v) {
  q <- mixed_only(filter(s,ym_ok(enlist_ym),is.finite(.data[[v]])),"enlist_ym")
  u <- switch(v,age="years",height_cm="cm",weight_kg="kg","probability")
  plain_gap(q,v) %>% mutate(measure=v,unit=u,mean_other=avg(q[[v]][q$afr==0]),
    mean_B=avg(q[[v]][q$afr==1]),outcome_sd=sd(q[[v]]),
    standardised=estimate/outcome_sd,standardised_low=ci_low/outcome_sd,
    standardised_high=ci_high/outcome_sd,.before=1)
}))
save_tab("pre_entry",pre)
model_table <- function(name,title,q,label,notes) table_out(name,title,
  c("Comparison","Estimate","SE","df","p","N","B"),data.frame(
    label=label,b=fmt(q$estimate),se=fmt(q$se),df=fmt(q$df,1),p=fmt(q$p),n=q$n,afr=q$afr_n),
  notes)
model_table("pre_entry","Recorded characteristics at entry",pre,pre$measure,
 "Binary differences are fractions; physical measures are in years, cm or kg. Each comparison uses only mixed months with the trait observed. Current membership and past service are distinct questions.")
rat <- bind_rows(lapply(c("All rated","Rated 3/c Troopers"),function(lab) {
  q <- if(lab=="All rated") s else filter(s,is_trooper_3c==1)
  q <- filter(q,is.finite(character_score),ym_ok(enlist_ym)) %>%
    mutate(good=as.numeric(character_score>=5),very_good=as.numeric(character_score>=6))
  bind_rows(lapply(c("character_score","good","very_good"),function(v) plain_gap(q,v) %>%
    mutate(sample=lab,measure=v,unit=ifelse(v=="character_score","rating points","probability"))))
}))
save_tab("ratings",rat)
model_table("ratings","Terminal ratings",rat,paste(rat$sample,rat$measure),
 "Only recorded scores enter. Good or better is at least 5; Very Good or Exemplary is at least 6. Binary effects are fractions. Month FE with month-clustered CR2.")

# P1: no missing-country exclusion for B in the main fit. Pairwise reference
# change is made in the same multigroup model, not a binary pooled regression.
og <- filter(h,contract_years %in% 1:3) %>% mutate(origin=case_when(
  afr==1L~"Afrikaner",is.na(country)~"Missing",country %in% c("England","Scotland",
  "Ireland","Wales","Canada")~as.character(country),country=="Australia"|region=="Australasia"~
    "Australasia",southern %in% TRUE~"Southern Africa other",TRUE~"Other recorded")) %>%
  filter(origin!="Missing")
sample_add("Origin groups",og)
origin_fit <- function(ref) {
  d <- mutate(og,origin=relevel(factor(origin),ref=ref))
  terms <- colnames(model.matrix(~origin,d))[-1]
  fe_fit(d,"contract_years","origin",terms) %>% mutate(reference=ref,
    comparison=sub("^origin","",term),unit="years") %>%
    left_join(count(d,comparison=as.character(origin),name="group_n"),by="comparison")
}
oz <- bind_rows(origin_fit("England"),origin_fit("Afrikaner"))
save_tab("origin_groups",oz)
model_table("origin_groups","Signed terms by origin group",oz,
  paste(oz$comparison,"vs",oz$reference),
  "Canonical spells; B takes precedence over country. Missing-country others are excluded; missing-country B spells are retained. The reference changes, not the sample. Pairwise p-values are not simultaneous tests.")
sym <- filter(h,contract_years %in% 1:3,!is.na(country))
save_tab("origin_symmetric",mutate(plain_gap(sym,"contract_years"),unit="years",
                                  comparison="B vs all others, recorded country"))

# Matching reproduces 09 P3 with 11's corrected previous-service variable.
matchbase <- filter(h,contract_years %in% 1:3,!is.na(signed_at),signed_at!="",is.finite(age)) %>%
  mutate(band=cut(age,c(-Inf,20,25,30,35,Inf)),farm=coalesce(as.integer(farmer),-1L),
         army=coalesce(as.integer(served_army_raw),-1L))
mc <- make_cells(matchbase,c("enlist_ym","signed_at","band","farm","army"))
mc <- mixed_only(mc,"cid"); sample_add("Matched spells",mc)
mt <- left_join(cell_contrasts(mc,"contract_years","cid"),
                distinct(mc,cell=cid,enlist_ym),by="cell")
if(!nrow(mt)) stop("No matching support")
by_m <- mt %>% group_by(enlist_ym) %>% summarise(diff=weighted.mean(delta,a),w=sum(a),.groups="drop")
mb <- weighted.mean(by_m$diff,by_m$w)
cem <- tibble(estimate=mb,se=if(nrow(by_m)>1) sqrt(sum(by_m$w^2*(by_m$diff-mb)^2))/sum(by_m$w)
  else NA_real_,n=nrow(mc),afr_n=sum(mc$afr),cells=nrow(mt),months=nrow(by_m),unit="years")
save_tab("matching",cem)
ctl <- c("age","height_cm","weight_kg","married","farmer","served_army_raw")
cd <- h %>% filter(if_all(all_of(ctl),~is.finite(.x)))
sample_add("Sensitivity complete cases",cd)
rhs <- paste(c("afr",ctl),collapse=" + ")
lmfull <- lm(as.formula(paste("contract_years ~",rhs,"+ factor(enlist_ym)")),cd)
f2 <- summary(lmfull)$coefficients["afr","t value"]^2/df.residual(lmfull)
ch <- tibble(restricted=plain_gap(cd,"contract_years")$estimate,adjusted=unname(coef(lmfull)["afr"]),
  adjusted_cr2_se=fe_fit(cd,"contract_years",rhs)$se,partial_r2=f2/(1+f2),
  robustness_value=if(f2==0) 0 else 2*f2/(sqrt(f2^2+4*f2)+f2),n=nrow(cd),afr_n=sum(cd$afr))
save_tab("sensitivity",ch)
table_out("sensitivity","Matching and selection sensitivity",c("Quantity","Value","N","B"),
  data.frame(label=c("Matched ATT (years)","Matched SE","Month FE (years)","Adjusted (years)",
    "Partial R2","Robustness value"),value=fmt(c(cem$estimate,cem$se,ch$restricted,ch$adjusted,
    ch$partial_r2,ch$robustness_value)),N=c(rep(cem$n,2),rep(ch$n,4)),
    Afr=c(rep(cem$afr_n,2),rep(ch$afr_n,4))),
  c("Matching uses canonical terms, month, as-recorded signing place, age band, farming and reported previous service; missing binary controls form separate categories. Its SE is the original between-month score SE.",
    "Sensitivity uses the fixed complete-case sample. The Cinelli-Hazlett robustness value is for reducing the OLS point estimate to zero, not for a cluster-robust significance threshold."))

# 09 P2: identical canonical spell sample in both fits; not 03's cohort dummies.
sv <- filter(s,ym_ok(enlist_ym),contract_years %in% 1:3,is.finite(tenure_days),tenure_days>0) %>%
  mutate(event0=as.integer(discharge_cause_clean %in% "Dismissed"),mon=factor(enlist_ym),
         termf=factor(contract_years))
sample_add("Dismissal hazards, canonical positive tenure",sv)
ep <- bind_rows(mutate(sv,tstart=0,tstop=pmin(180,tenure_days),
                       event=event0*(tenure_days<=180),early=afr,late=0L,window="Early"),
     filter(sv,tenure_days>180) %>% mutate(tstart=180,tstop=tenure_days,event=event0,
                                           early=0L,late=afr,window="Late"))
coxout <- bind_rows(lapply(c("Month strata","Month by term strata"),function(lab) {
  ff <- if(lab=="Month strata") Surv(tstart,tstop,event)~early+late+strata(mon) else
    Surv(tstart,tstop,event)~early+late+strata(mon,termf)
  m <- coxph(ff,data=ep,cluster=mon,ties="efron")
  b <- coef(m)[c("early","late")]; se <- sqrt(diag(vcov(m)))[c("early","late")]
  if(any(!is.finite(b))||any(!is.finite(se))||any(se<=0)) stop("Unusable dismissal hazard fit")
  tibble(spec=lab,window=c("Early","Late"),log_hr=unname(b),se_log_hr=unname(se),
    hr=unname(exp(b)),hr_low=unname(exp(b-1.959964*se)),hr_high=unname(exp(b+1.959964*se)),
    p=unname(2*pnorm(-abs(b/se))),n=nrow(sv),afr_n=sum(sv$afr),episodes=nrow(ep)) %>%
    left_join(ep %>% group_by(window) %>% summarise(events=sum(event),events_B=sum(event*afr),
      at_risk=n(),at_risk_B=sum(afr),.groups="drop"),by="window")
}))
save_tab("dismissal",coxout)
table_out("dismissal","Recorded dismissal on the tenure time scale",
  c("Baseline","Window","HR","Low","High","p","Events","B events"),
  transmute(coxout,spec,window,HR=fmt(hr),lo=fmt(hr_low),hi=fmt(hr_high),p=fmt(p),events,events_B),
  sprintf("Same %d spells in both models. Early is through day 180 inclusive. Other ends are censored. Efron ties; robust SEs clustered by enlistment month. Term stratification conditions on the signed engagement.",nrow(sv)))

# Depot figure: replicate 16's conservative mapped SA region filter.
dep <- filter(h,date_enlist>=as.Date("1902-06-01"),sign_area=="South Africa",
              !is.na(signed_std)) %>% group_by(site=signed_std,afr) %>% summarise(
  n=n(),one_n=sum(contract_years==1),canonical_n=sum(contract_years %in% 1:3),.groups="drop") %>%
  group_by(site) %>% filter(n_distinct(afr)==2,min(n)>=5) %>% ungroup() %>%
  mutate(one_share=one_n/n,canonical_one_share=one_n/na_if(canonical_n,0L))
save_tab("depot",dep)
table_out("depot","One-year terms by signing station",
  c("Station","B","One-year spells","Spells","Share (%)"),
  transmute(dep,site,afr,one_n,n,pct=fmt(100*one_share,1)),
  sprintf("Post-May 1902. %d standardised stations with at least five observed-term spells in each group. The conservative South Africa filter includes Transvaal and Orange River Colony; it does not infer geography for the composite Cape/Natal/other region. Station is not recruitment channel.",n_distinct(dep$site)))

# Sample rows for appendix fits and partitions. For profiles, add the
# outcome-specific observed N for BOTH groups, not merely the base cohort.
for(z in list(mutate(pre,label=paste("Pre-entry",measure)),
              mutate(rat,label=paste(sample,measure)),
              mutate(book$models,label=paste("Campaign",field,model,outcome)))) {
  samples[[length(samples)+1L]] <- distinct(transmute(z,sample=label,n,afr_n))
}
pr <- filter(book$profile,panel!="A")
samples[[length(samples)+1L]] <- pr %>% group_by(panel,measure) %>%
  summarise(afr_n=sum(n[g %in% 3:4]),n=sum(n),.groups="drop") %>%
  transmute(sample=paste("Profile",panel,measure),n,afr_n)
samples[[length(samples)+1L]] <- transmute(quarters,sample=paste("Quarter gap",quarter_start),n,afr_n)
flow <- distinct(bind_rows(samples))
save_tab("samples",flow)
blocks <- split(seq_len(nrow(flow)),ceiling(seq_len(nrow(flow))/20))
for(i in seq_along(blocks)) {
  q <- flow[blocks[[i]],]
  table_out("samples","Samples used in the final exhibits",c("Sample","Spells","B spells"),q,
    "Rows are analysis samples, not successive attrition steps. The profile uses first dated spells; each observed-trait row uses its own denominator.",i>1)
}

# Numeric facts from the actual in-memory exhibit frames. Preserve distinct
# group/term/window keys. Never use row positions as identifiers.
key_fields <- c("block","spec","model","method","sample","measure","outcome","period","window",
  "target","panel","contrast","control_step","field","category","group","column","cl","resolution",
  "site","order_class","partition","frequency","comparison","reference","definition","grp",
  "term_bin","term","term_label","g","afr","contract_years","years","first_term","second_term",
  "enlist_ym","omitted_month","quarter_start","period_start","date_enlist","wage_bin","start")
unit_for <- function(file,col,q,i) {
  if(col %in% c("p","wild_p","mc_se","share","agreement","probability","other_prob","afr_prob") ||
     grepl("share|_prob$|_p$|_r2$|^r_squared$|^partial_r2$|^robustness_value$",col)) return("fraction")
  if(grepl("elapsed",col)) return("seconds")
  if(col=="df") return("degrees of freedom")
  if(col=="seed") return("RNG seed")
  if(grepl("^hr($|_)|^log_hr$|^se_log_hr$",col))
    return(if(col %in% c("log_hr","se_log_hr")) "log hazard ratio" else "hazard ratio")
  if(col=="t_observed") return("t statistic")
  if(grepl("^standardised",col)) return("outcome SD")
  if(col %in% c("estimate","se","ci_low","ci_high","att","difference","left","right",
                "value","mean_other","mean_B","outcome_sd")) {
    if("unit" %in% names(q)) return(as.character(q$unit[i]))
    if(file=="models") return("probability")
    return("outcome units")
  }
  if(col %in% c("restricted","adjusted","adjusted_cr2_se","headline","cr1_se")) return("years")
  if(grepl("mean_.*wage|paired_first$|paired_next$|paired_mean|mean_.*change|mean_next_minus|^wage_bin$|^mode$|schedule_rate|^mean_pay$",col))
    return("shillings/day")
  if(grepl("^mean_",col)) return("outcome units")
  if(grepl("months|clusters|cells|^large_cells$",col)) return("count")
  if(col %in% c("reps","exceedances")) return("draws")
  if(col=="persons") return("persons")
  "count"
}
fact_parts <- list()
for(nm in sort(ls(book))) {
  q <- get(nm,book)
  if(!nrow(q)) next
  keys <- intersect(key_fields,names(q))
  # 12 count rows and profile measures have explicit unit/group columns.
  # When an exhibit has just one row it does not need a dimension column.
  if(nrow(q)>1 && (!length(keys) || anyDuplicated(as.data.frame(q[keys]))))
    stop("Ambiguous fact dimensions in final_",nm)
  lab <- rep(paste0("B | ",nm),nrow(q))
  if(nm=="definitions") lab <- rep("Classification audit",nrow(q))
  for(k in keys) lab <- paste0(lab," | ",k,"=",as.character(q[[k]]))
  vals <- setdiff(names(q)[vapply(q,function(x) is.numeric(x)&&!inherits(x,c("Date","POSIXt")),logical(1))],keys)
  for(v in vals) {
    keep <- which(is.finite(q[[v]]))
    if(!length(keep)) next
    fact_parts[[length(fact_parts)+1L]] <- tibble(name=paste0(lab[keep]," | ",v),
      value=as.double(q[[v]][keep]),unit=vapply(keep,function(i) unit_for(nm,v,q,i),character(1)),
      sample=lab[keep],source_exhibit=paste0("final_",nm,".csv"))
  }
}
facts <- bind_rows(fact_parts)
stopifnot(!anyDuplicated(facts$name),!anyNA(facts$value))
write_csv(facts,file.path(stage,"csv","final_facts.csv"),na="")

# Publish only after computation and fact-validation succeed. Remove obsolete
# final_* files only after the new files have been successfully copied.
for(dir in c("csv","tables")) {
  src <- list.files(file.path(stage,dir),full.names=TRUE)
  dest <- file.path(out,dir)
  stopifnot(length(src)>0L,all(file.copy(src,dest,overwrite=TRUE)))
  stale <- setdiff(list.files(dest,pattern="^final_",full.names=TRUE),
                   file.path(dest,basename(src)))
  if(length(stale)) unlink(stale)
}
unlink(stage,recursive=TRUE)
say("Published ",length(ls(book))," exhibit CSVs plus final_facts.csv (",nrow(facts),
    " numeric facts). Total build seconds=",fmt(proc.time()[["elapsed"]]-tic,1),".")
