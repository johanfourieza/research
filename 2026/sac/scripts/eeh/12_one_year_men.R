source("10_setup.R")
say <- start_run("12_one_year_men")
s <- load_sac(TRUE,say)

close_arg <- Sys.getenv("SAC_ENTRY_CLOSE","")
entry_close <- if(nzchar(close_arg)) as.Date(close_arg) else max(s$date_enlist,na.rm=TRUE)
stopifnot(!is.na(entry_close))

add_months <- function(x,k) {
  x <- as.Date(x); k <- rep_len(k,length(x))
  ans <- as.Date(rep(NA_character_,length(x)))
  i <- which(!is.na(x)&is.finite(k))
  if (!length(i)) return(ans)
  j <- as.integer(format(x[i],"%Y"))*12L+as.integer(format(x[i],"%m"))-1L+k[i]
  firstday <- function(j) as.Date(sprintf("%04d-%02d-01",j%/%12,j%%12+1))
  lo <- firstday(j); hi <- firstday(j+1)-1
  ans[i] <- lo+pmin(as.integer(format(x[i],"%d"))-1L,as.integer(hi-lo))
  ans
}

a <- s %>% filter(contract_years %in% c(1,3)) %>%
  mutate(g=1L+2L*afr+as.integer(contract_years==3))
d <- filter(a,first)
stopifnot(all(d$date_enlist<=entry_close),!anyNA(d$person),!anyDuplicated(d$person))
d <- d %>% mutate(
  junnov=as.integer(date_enlist>=as.Date("1902-06-01") &
                      date_enlist<as.Date("1902-12-01")),
  rank=if_else(is.na(title_clean),NA_character_,as.character(rank_cat)),
  covered=add_months(add_months(date_enlist,12*contract_years),18)<=entry_close,
  later18=if_else(covered,as.integer(later),NA_integer_),
  cause=discharge_cause_clean,rated=as.integer(!is.na(character_score)),
  unknown=as.integer(is.na(cause)))
group_names <- c("Other 1y","Other 3y","Afrikaner 1y","Afrikaner 3y")

A <- bind_rows(lapply(1:4,function(j) {
  q <- filter(a,g==j)
  tibble(panel="A",measure=c("All spells","First dated spells",
    "All spells, Jun-Dec 1902","First spells, Jun-Dec 1902"),g=j,
    value=c(nrow(q),sum(q$first),sum(jundec(q$date_enlist),na.rm=TRUE),
            sum(q$first & jundec(q$date_enlist),na.rm=TRUE)),unit="count",
    n=NA_integer_)
}))

metrics <- list()
add <- function(panel,label,x,unit="percent",stat="mean") {
  stopifnot(length(x)==nrow(d))
  metrics[[length(metrics)+1L]] <<- list(panel=panel,label=label,x=as.numeric(x),
                                         unit=unit,stat=stat)
}
add("B","Jun-Nov 1902",d$junnov)
top <- d %>% filter(!is.na(place_key)) %>% count(site,sort=TRUE) %>%
  arrange(desc(n),site) %>% head(4L) %>% pull(site)
for (v in top) add("B",paste("Signed:",v),ifelse(is.na(d$place_key),NA,d$site==v))
for (v in c("South Africa","Overseas","Unreviewed","Missing"))
  add("B",paste("Signing area:",v),d$sign_area==v)
add("B","Southern African origin, known origin",d$southern)
add("B","Origin unclassified",is.na(d$southern))
add("B","Origin England, country recorded",d$country=="England")

for (v in c("Trooper","Constable","NCO","Specialist"))
  add("C",paste("Rank:",v),d$rank==v)
add("C","3/c Trooper",d$is_trooper_3c)
add("C","Short-form recording pattern",d$short_form)
add("C","Previous army service",d$served_army_raw)
add("C","Present campaign service",d$war_service)
add("C","Current army membership",d$belongs_army)
for (v in 1:3) add("C",paste("Calling class",v),d$class==v)
add("C","Farmer",d$farmer); add("C","Age",d$age,"years")
add("C","Married",d$married); add("C","Height",d$height_cm,"cm")
add("C","Weight",d$weight_kg,"kg")
add("C","Dutch mention, language recorded",d$dutch_mention)
add("C","Daily wage",d$wage,"shillings")
add("C","Month-term modal rate",d$schedule_rate,"shillings")
add("C","Title-year leave-one-out wage",d$wage_schedule,"shillings")

add("D","Median recorded tenure",d$tenure_days,"days","median")
add("D","Time expired",d$cause=="Time expired")
early <- function(type) {
  case_when(!is.na(d$cause) & d$cause!=type ~ 0,
    d$tenure_days>180 ~ 0,d$cause==type & d$tenure_days<=180 ~ 1,TRUE ~ NA_real_)
}
add("D","Dismissed by day 180",early("Dismissed"))
add("D","Deserted by day 180",early("Deserted"))
add("D","Voluntary exit",ifelse(is.na(d$cause),NA,
                                d$cause %in% c("Purchase","Free discharge","Resigned")))
add("D","Retrenched",d$cause=="Retrenched"); add("D","Transfer",d$cause=="Transfer")
add("D","Cause unclassified",d$unknown); add("D","Rated",d$rated)
add("D","Rating among rated",d$character_score,"points")
add("D","Later dated spell observed",d$later)
add("D","Later spell, 18-month coverage",d$later18)
add("D","Next term among returners",d$next_term,"years")
for(v in 1:3) add("D",paste("Next term",v,"year(s), known next term"),d$next_term==v)
add("D","Next daily wage among returners",d$next_wage,"shillings")

prof <- bind_rows(A,bind_rows(lapply(metrics,function(m) bind_rows(lapply(1:4,function(j) {
  x <- m$x[d$g==j]
  tibble(panel=m$panel,measure=m$label,g=j,value=(if(m$stat=="median") med(x) else avg(x))*
           ifelse(m$unit=="percent",100,1),unit=m$unit,n=sum(is.finite(x)))
})))))
prof$column <- group_names[prof$g]
csv(prof,"12_profile")

printed <- FALSE
for(pan in c("A","B","C","D")) {
  t <- filter(prof,panel==pan)
  measures <- unique(t$measure)
  for(chunk in split(measures,ceiling(seq_along(measures)/16))) {
    body <- data.frame(Measure=chunk,check.names=FALSE)
    for(j in 1:4) {
      q <- filter(t,g==j); q <- q[match(chunk,q$measure),]
      body[[group_names[j]]] <- if(pan=="A") fmt(q$value,0) else
        paste0(fmt(q$value,2)," [",q$n,"]")
    }
    tex("12_profile",paste("One- and three-year men: panel",pan),names(body),body,
        c(sprintf("Four groups contain %s first dated spells, respectively. Brackets give observed denominators. Binary entries are percentages.",paste(tabulate(d$g,4),collapse=", ")),
        switch(pan,A="All-spell counts include repeats; dated firsts are selected before filtering by term.",
          B="Top signing places use known places; area categories include unknowns. Unreviewed places have not been classified as local or overseas.",
          C="Short form is a recording proxy. Dutch mention requires an informative language entry. The modal rate pools both groups in each month and term; tied modes are missing.",
          D=paste0("Specific exit shares use classified causes; early events also use known timing or a known competing cause. Later entry requires a strictly later date. The coverage restriction requires 18 calendar months after scheduled expiry by ",entry_close,"."))),
        append=printed)
    printed <- TRUE
  }
}

wmedian <- function(x,w) {
  i <- order(x); x <- x[i]; w <- w[i]; cw <- cumsum(w)/sum(w)
  j <- which(cw>=0.5-1e-12)[1]
  if(abs(cw[j]-0.5)<1e-12 && j<length(x)) mean(x[c(j,j+1L)]) else x[j]
}

# Target: ALL non-Afrikaner one-year first entrants in retained months,
# not just those with a recorded value of the particular outcome.
ref_people <- d %>% filter(g==1L,ym_ok(enlist_ym)) %>% distinct(enlist_ym,person)
ref <- count(ref_people,enlist_ym,name="target_n")
contrast <- function(m,left_id,right_id) {
  t <- tibble(person=d$person,g=d$g,enlist_ym=d$enlist_ym,x=m$x) %>%
    filter(g %in% c(left_id,right_id),ym_ok(enlist_ym),is.finite(x)) %>%
    group_by(enlist_ym) %>% filter(n_distinct(g)==2L) %>% ungroup() %>%
    left_join(ref,by="enlist_ym") %>% group_by(enlist_ym,g) %>%
    mutate(w=target_n/n()) %>% ungroup()
  stopifnot(!anyNA(t$w),!anyDuplicated(t$person))

  L <- t[t$g==left_id,,drop=FALSE]; R <- t[t$g==right_id,,drop=FALSE]
  nL <- n_distinct(L$person); nR <- n_distinct(R$person)
  mm <- unique(t$enlist_ym)
  ref_count <- sum(ref$target_n[ref$enlist_ym %in% mm])
  ref_check <- n_distinct(ref_people$person[ref_people$enlist_ym %in% mm])
  stopifnot(nL==nrow(L),nR==nrow(R),ref_count==ref_check,
            setequal(L$enlist_ym,R$enlist_ym),
            (length(mm)>0L)==(nL>0L && nR>0L),
            abs(sum(L$w)-ref_count)<1e-7,abs(sum(R$w)-ref_count)<1e-7)
  val <- function(q) {
    if(!nrow(q)) return(NA_real_)
    (if(m$stat=="median") wmedian(q$x,q$w) else weighted.mean(q$x,q$w))*
      ifelse(m$unit=="percent",100,1)
  }
  lval <- val(L); rval <- val(R)
  tibble(contrast=paste(group_names[left_id],"minus",group_names[right_id]),
         measure=m$label,panel=m$panel,unit=ifelse(m$unit=="percent","pp",m$unit),
         left=lval,right=rval,difference=lval-rval,left_n=nL,right_n=nR,
         months=length(mm),ref_on_support=ref_count)
}
cs <- bind_rows(lapply(metrics,function(m) bind_rows(contrast(m,1L,2L),contrast(m,3L,1L))))
csv(cs,"12_standardised_contrasts")
ms <- unique(cs$measure); printed <- FALSE
clabs <- unique(cs$contrast)
stopifnot(length(clabs)==2L)
for(chunk in split(ms,ceiling(seq_along(ms)/18))) {
  x <- cs[cs$contrast==clabs[1],]; x <- x[match(chunk,x$measure),]
  y <- cs[cs$contrast==clabs[2],]; y <- y[match(chunk,y$measure),]
  body <- data.frame(Measure=chunk,D1=fmt(x$difference,2),L1=x$left_n,R1=x$right_n,
                     D2=fmt(y$difference,2),L2=y$left_n,R2=y$right_n)
  tex("12_contrasts","Month-standardised first-spell contrasts",
    c("Measure","Gap 1","Left N","Right N","Gap 2","Left N","Right N"),body,
    c(paste0("Gap 1: ",clabs[1],". Gap 2: ",clabs[2],"."),
      "Counts are distinct persons with an observed outcome in overlapping months. Weights target all other one-year first entrants in those months. Percentages differ in percentage points; the tenure contrast compares weighted medians."),append=printed)
  printed <- TRUE
}

fig <- d %>% mutate(exit_group=case_when(is.na(cause) ~ "Unclassified",
    cause %in% c("Dismissed","Deserted","Time expired","Retrenched","Transfer") ~ cause,
    cause %in% c("Free discharge","Purchase","Resigned") ~ "Voluntary",
    TRUE ~ "Other classified"),
    next_group=case_when(!later ~ "No later dated entry",is.na(next_term) ~ "Term unknown",
      next_term==1 ~ "One year",next_term==2 ~ "Two years",next_term==3 ~ "Three years",
      TRUE ~ "Other term"))
figpart <- function(v,label) fig %>% count(afr,contract_years,category=.data[[v]]) %>%
  group_by(afr,contract_years) %>% mutate(total=sum(n),share=n/total,panel=label) %>% ungroup()
csv(bind_rows(figpart("exit_group","Recorded exit"),figpart("next_group","Subsequent entry")),
    "12_first_spell_outcomes")
say("Profile N=",nrow(d),"; entry endpoint=",as.character(entry_close),
    "; 18-month eligible=",sum(d$covered),"; contrasts=",nrow(cs),
    "; empty overlaps=",sum(cs$months==0L),"; all person/weight checks passed.")
