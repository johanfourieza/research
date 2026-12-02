# Released version of EEH_revision/code/10_setup.R (Fourie, Inwood and Mariotti, EEH submission, Dec 2026).
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(clubSandwich)
})
root <- NULL  # private raw inputs are not distributed; see build_sac() below
out <- "../../output_eeh"
for (v in c("tables","csv","logs"))
  dir.create(file.path(out,v),recursive=TRUE,showWarnings=FALSE)
seed <- 190208L

start_run <- function(tag) {
  set.seed(seed)
  f <- file.path(out,"logs",paste0(tag,".txt"))
  writeLines(character(),f)
  say <- function(...) {
    z <- paste0(...,collapse="")
    cat(z,"\n",sep="")
    cat(z,"\n",file=f,append=TRUE,sep="")
  }
  say(tag,"; seed=",seed,"; R ",as.character(getRversion()),
      "; clubSandwich ",as.character(packageVersion("clubSandwich")))
  say
}
csv <- function(d,name) write_csv(d,file.path(out,"csv",paste0(name,".csv")),na="")
avg <- function(x) if(any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
med <- function(x) if(any(is.finite(x))) median(x[is.finite(x)]) else NA_real_
fmt <- function(x,k=3L) ifelse(is.finite(x),formatC(x,format="f",digits=k),"--")
tex_escape <- function(x) {
  x <- as.character(x)
  for(ch in c("&","%","_","#","$")) x <- gsub(ch,paste0("\\",ch),x,fixed=TRUE)
  x
}
tex <- function(file,caption,heads,body,notes,append=FALSE) {
  stopifnot(length(heads)==ncol(body))
  ln <- function(x) paste0(paste(tex_escape(x),collapse=" & ")," \\\\")
  z <- c("\\begin{table}[htbp]","\\centering","\\begin{threeparttable}",
    paste0("\\caption{",tex_escape(caption),"}"),"\\small",
    paste0("\\begin{tabular}{@{}l",strrep("r",length(heads)-1L),"@{}}"),
    "\\toprule",ln(heads),"\\midrule",if(nrow(body)) apply(as.matrix(body),1,ln),
    "\\bottomrule","\\end{tabular}","\\begin{tablenotes}[flushleft]",
    "\\footnotesize",paste0("\\item ",tex_escape(notes)),"\\end{tablenotes}",
    "\\end{threeparttable}","\\end{table}")
  cat(paste(z,collapse="\n"),"\n",file=file.path(out,"tables",paste0(file,".tex")),
      append=append,sep="")
}
ym_ok <- function(x) !is.na(x) & x!=""
jundec <- function(x) x>=as.Date("1902-06-01") & x<as.Date("1903-01-01")
peak_month <- function(x) x %in% c("1902-07","1902-08","1902-09")
identity02 <- function(x) {
  x <- iconv(as.character(x),from="",to="ASCII//TRANSLIT")
  x <- tolower(trimws(x)); x[x==""] <- NA_character_
  gsub("[^[:alnum:]]","",x)
}
txt <- function(x) tolower(trimws(as.character(x)))
blankdot <- function(x) is.na(x) | txt(x) %in% c("",".")
inform <- function(x) !blankdot(x) & !(txt(x) %in% "none")
kt <- function(x) { x <- txt(x); x[!inform(x)] <- NA_character_; x }
nk <- function(x) { x <- identity02(kt(x)); x[x %in% ""] <- NA_character_; x }
numkey <- function(x) {
  z <- kt(x); ok <- !is.na(z) & grepl("^[0-9]+(\\.0+)?$",z)
  a <- rep(NA_integer_,length(z))
  a[ok] <- suppressWarnings(as.integer(as.numeric(z[ok])))
  a
}
trim_key <- function(x) {
  x <- trimws(as.character(x)); x[x %in% ""] <- NA_character_; x
}

raw_index <- function(s,r) {
  ry <- numkey(r$Year); rd <- numkey(r$Day)
  mm <- sub("\\.$","",kt(r$Month))
  rm <- coalesce(numkey(r$Month),match(mm,tolower(month.name)),match(mm,tolower(month.abb)))
  day <- ifelse(!is.na(ry)&ry>=1000&ry<=9999&rm %in% 1:12&rd %in% 1:31,
                sprintf("%04d-%02d-%02d",ry,rm,rd),NA_character_)
  a <- data.frame(sn=nk(s$surname),gn=nk(s$names_orig),
                  day=format(as.Date(s$date_enlist),"%Y-%m-%d"),img=kt(s$img),id=kt(s$id))
  b <- data.frame(sn=nk(r$Surname),gn=nk(r$Names),day=day,img=kt(r$IMG),id=kt(r$Unique))
  key <- function(d,k) {
    v <- do.call(paste,c(as.list(d[k]),sep="\034"))
    v[!complete.cases(d[k])] <- NA_character_; v
  }
  uniq <- function(x) which(!is.na(x)&!duplicated(x)&!duplicated(x,fromLast=TRUE))
  prop <- lapply(list(c("sn","gn","day"),c("sn","gn","img"),c("img","id","day"),
                      c("sn","img","day")),function(k) {
    x <- key(a,k); y <- key(b,k); i <- uniq(x); j <- uniq(y)
    tibble(i=i,r=j[match(x[i],y[j])]) %>% filter(!is.na(r))
  })
  p <- distinct(bind_rows(prop)); i <- p$i; j <- p$r
  agree <- function(x,y) is.na(x)|is.na(y)|x==y
  dup <- function(x) duplicated(x)|duplicated(x,fromLast=TRUE)
  keep <- !dup(i)&!dup(j)&agree(a$sn[i],b$sn[j])&agree(a$gn[i],b$gn[j])&
    agree(a$day[i],b$day[j])
  ix <- rep(NA_integer_,nrow(s)); ix[i[keep]] <- j[keep]
  stopifnot(!anyDuplicated(na.omit(ix)))
  ix
}
add_original <- function(s,say) {
  r <- suppressWarnings(readxl::read_excel(file.path(root,"SAC final.xlsx"),sheet="Original",
    col_types="text",trim_ws=FALSE,progress=FALSE,.name_repair="minimal"))
  ix <- raw_index(s,r); link <- !is.na(ix)
  say("Original links: ",sum(link),"/",nrow(s))
  if(sum(link)!=10379L || nrow(s)!=10399L) stop("Link totals differ from audit 00")
  get <- function(v) txt(r[[v]][ix])
  sw <- get("Served in Army"); war <- get("Serve in the South African War")
  yes <- function(x) grepl("^(yes|y|1)[.[:space:]]*$",x) |
    grepl("^yes\\b[,:; -]+",x,perl=TRUE)
  no <- function(x) grepl("^(no|n|0|never)[.[:space:]]*$",x)
  neg <- function(x) grepl("\\b(no|not|never|none)\\b",x,perl=TRUE)
  unit <- grepl(paste0("\\b(scouts?|yeomanry|regiments?|regt|battalions?|",
    "infantry|artillery|cavalry|dragoons?|hussars?|lancers?|grenadiers?|",
    "fusiliers?|guards|rifles|mounted rifles|imperial light horse|",
    "royal engineers|army service corps|imperial bushmen)\\b"),sw,perl=TRUE)
  dates <- grepl(paste0("\\b(18|19)[0-9]{2}\\b|",
    "\\b[0-9]{1,2}[./-][0-9]{1,2}[./-][0-9]{2,4}\\b|",
    "\\b(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]*",
    "[ .,/-]+[0-9]{2,4}\\b"),war,perl=TRUE)
  s$linked <- link
  s$served_rule <- case_when(!link~"unlinked",blankdot(sw)~"blank/dot",
    no(sw)~"no",yes(sw)&!neg(sw)~"yes",unit&!neg(sw)~"unit",TRUE~"unclassified reply")
  s$served_army_raw <- case_when(s$served_rule %in% c("yes","unit")~1L,
                                 s$served_rule=="no"~0L,TRUE~NA_integer_)
  s$war_service <- case_when(!link|blankdot(war)~NA_integer_,no(war)~0L,
                             (yes(war)|dates)&!neg(war)~1L,TRUE~NA_integer_)
  s$belongs_army[link & blankdot(get("Belong to Army"))] <- NA_integer_
  s$scout_yeomanry_mention <- ifelse(link & inform(sw),
    as.integer(grepl("\\b(scouts?|yeomanry)\\b",sw,perl=TRUE)&!neg(sw)),NA_integer_)
  l <- get("Languages"); o <- get("Other languages?")
  s$lang_recorded <- ifelse(link,as.integer(inform(l)|inform(o)),NA_integer_)
  mention <- function(pat) ifelse(s$lang_recorded %in% 1L,
    as.integer(grepl(pat,l,perl=TRUE)|grepl(pat,o,perl=TRUE)),NA_integer_)
  s$dutch_mention <- mention("dutch|hollands|\\btaal\\b|flemish")
  s$english_mention <- mention("\\benglish\\b")
  s$short_form <- ifelse(link,as.integer(blankdot(get("Ride")) & blankdot(get("Shoot")) &
                                  blankdot(get("Swim")) & blankdot(l)),NA_integer_)
  s
}

read_map <- function(path,fields) {
  m <- read_csv(path,col_types=cols(.default=col_character()),trim_ws=FALSE,
                na=c("","NA"),progress=FALSE,show_col_types=FALSE)
  if(!all(fields %in% names(m))) stop("Map schema error")
  m <- mutate(m[,fields,drop=FALSE],across(everything(),trim_key))
  if(anyNA(m[[1L]])||anyDuplicated(m[[1L]])) stop("Missing/duplicate trimmed map key")
  m
}
opaque <- function(key,unknown,prefix) {
  u <- sort(unique(key[unknown]),method="radix")
  z <- rep(NA_character_,length(key))
  z[unknown] <- sprintf("%s %03d",prefix,match(key[unknown],u)); z
}
map_fields <- function(s,say) {
  sm <- read_map("place_map_signed.csv",c("signed_at","signed_std","signed_region"))
  rm <- read_map("place_map_recruited.csv",c("where_recruited","recruit_area"))
  regions <- c("Transvaal","Swaziland","Orange River Colony","Cape, Natal or other","Overseas")
  stopifnot(all(rm$recruit_area %in% c("Southern Africa","Overseas","Unknown")),
    all(na.omit(sm$signed_region) %in% regions),all(is.na(sm$signed_std)==is.na(sm$signed_region)))
  if(anyDuplicated(distinct(sm,signed_std,signed_region)$signed_std))
    stop("Standard signing place has conflicting regions")
  k <- trim_key(s$signed_at); r <- trim_key(s$where_recruited)
  i <- match(k,sm$signed_at); j <- match(r,rm$where_recruited)
  su <- !is.na(k)&is.na(i); ru <- !is.na(r)&is.na(j)
  std <- sm$signed_std[i]; reg <- sm$signed_region[i]
  std[su] <- opaque(k,su,"Unreviewed site")[su]
  area <- rm$recruit_area[j]; area[ru] <- "Unknown"; area[is.na(r)] <- "Missing"
  legacy <- case_when(is.na(std)~"Missing",su~"Unreviewed",reg=="Overseas"~"Overseas",
    reg=="Swaziland"~"Swaziland",reg %in% c("Transvaal","Orange River Colony")~"South Africa",
    TRUE~"Cape, Natal or other")
  say("Signing/recruitment map unmatched nonblank spells: ",sum(su),"/",sum(ru))
  tibble(place_key=k,signed_std=std,signed_region=reg,site=coalesce(std,"Missing place"),
    sign_area=legacy,signed_map_status=case_when(is.na(k)~"Missing",su~"Unmapped",
      is.na(std)~"Mapped non-place",TRUE~"Mapped place"),
    recruit_area=area,recruit_fallback=opaque(r,ru,"Unreviewed recruitment site"),
    recruit_map_status=case_when(is.na(r)~"Missing",ru~"Unmapped",TRUE~"Mapped"))
}
mode_rate <- function(x) {
  t <- table(round(x[is.finite(x)],2))
  if(!length(t)||sum(t==max(t))!=1L) return(NA_real_)
  as.numeric(names(t)[which.max(t)])
}

# Use only the four required columns; never print a failing key or a CSV row.
add_definitions <- function(s,say) {
  path <- file.path(root,"EEH_revision","review","southern_others_for_review.csv")
  r <- suppressWarnings(read_csv(path,col_types=cols_only(id=col_character(),row=col_character(),
      dutch_reformed=col_character(),johan_afrikaner=col_character()),
      show_col_types=FALSE,progress=FALSE))
  if(!all(c("id","row","dutch_reformed","johan_afrikaner") %in% names(r)))
    stop("Private review schema mismatch")
  r <- transmute(r,ik=trim_key(id),rk=numkey(row),dr=toupper(trimws(dutch_reformed)),
                 decision=trimws(johan_afrikaner))
  keys <- c("ik","rk")
  if(!nrow(r)||anyNA(r)||anyDuplicated(r[keys])||!all(r$dr %in% c("TRUE","FALSE"))||
     !all(r$decision %in% c("0","1"))) stop("Invalid key, duplicate or incomplete decision in review")
  sk <- tibble(ik=trim_key(s$id),rk=numkey(s$row),pos=seq_len(nrow(s)))
  hits <- inner_join(r,sk,by=keys,na_matches="never")
  if(nrow(hits)!=nrow(r)||nrow(anti_join(r,sk,by=keys))||anyDuplicated(hits[keys])||
     anyDuplicated(hits$pos)) stop("Not exactly one clean spell per review key")
  s$drc <- as.character(s$religion) %in% "DRC"
  scope <- s$afr==0L & (s$southern %in% TRUE | s$drc)
  if(!setequal(hits$pos,which(scope))) stop("Review coverage differs from stated eligible spells")
  if(any((hits$dr=="TRUE")!=s$drc[hits$pos])) stop("Review/RDS DRC indicators disagree")
  s$review_positive <- FALSE
  s$review_positive[hits$pos] <- hits$decision=="1"
  # person is shared ONLY for name-verified IDs; all other spells have
  # their own person key. DRC and origin must co-occur on a single spell.
  s <- s %>% group_by(person) %>% mutate(
    afr_j=as.integer(afr==1L | any(review_positive)),
    boer=as.integer(afr_j==1L | any(drc & southern %in% TRUE))) %>% ungroup()
  stopifnot(all(s$afr<=s$afr_j),all(s$afr_j<=s$boer))
  say("Private review: ",nrow(r)," single matches; positive spells=",sum(s$review_positive),
      "; distinct positive persons=",n_distinct(s$person[s$review_positive]),
      "; B-A spells=",sum(s$afr_j-s$afr),"; C-B spells=",sum(s$boer-s$afr_j))
  s
}
defs <- c(A="afr",B="afr_j",C="boer")
definition_counts <- function(s) bind_rows(lapply(names(defs),function(k) {
  h <- s[s[[defs[[k]]]]==1L,]
  tibble(definition=k,spells=nrow(h),persons=n_distinct(h$person),drc_spells=sum(h$drc),
    drc_share=avg(h$drc),religion_recorded=sum(!blankdot(h$religion)),
    peak_spells=sum(peak_month(h$enlist_ym)))
}))

build_sac <- function(original=FALSE,say=message) {
  s <- as_tibble(readRDS(file.path(root,"sac_clean.rds"))) %>%
    mutate(.i=row_number(),sn=identity02(surname),gn=identity02(names_orig),
           spell=as.integer(afrikaans_reviewed)) %>% group_by(id) %>% mutate(
      verified=!is.na(id)&n_distinct(sn[!is.na(sn)])==1L&n_distinct(gn[!is.na(gn)])==1L,
      afr=if_else(verified & any(spell==1L,na.rm=TRUE),1L,spell),
      unresolved_repeat=!is.na(id)&n()>1L&!verified,person=if_else(verified,min(.i),.i)
    ) %>% ungroup() %>% mutate(date_enlist=as.Date(date_enlist),
      week=date_enlist-(as.integer(format(date_enlist,"%u"))-1L),
      belongs_army=as.integer(prior_army),very_good_or_exemplary=as.integer(character_score>=6),
      southern=case_when(country %in% c("Cape Colony","Natal","Transvaal","Orange River Colony",
        "South Africa","Rhodesia","Swaziland") | region %in% c("Southern Africa","Boer Republics")
        ~ TRUE,!is.na(country)~FALSE,TRUE~NA))
  stopifnot(!anyNA(s$afr),all(s$afr %in% 0:1))
  s <- add_definitions(s,say)
  if(original) s <- add_original(s,say)
  s <- bind_cols(s,map_fields(s,say))
  rates <- s %>% filter(ym_ok(enlist_ym),is.finite(contract_years)) %>%
    group_by(enlist_ym,contract_years) %>%
    summarise(schedule_rate=mode_rate(wage),rate_n=sum(is.finite(wage)),.groups="drop")
  s <- left_join(s,rates,by=c("enlist_ym","contract_years")) %>% group_by(person) %>%
    mutate(date_order=dense_rank(date_enlist)) %>% ungroup()
  dated <- s %>% filter(!is.na(date_enlist)) %>% arrange(person,date_enlist,row,.i) %>%
    distinct(person,date_enlist,.keep_all=TRUE) %>% group_by(person) %>%
    mutate(first=row_number()==1L,next_entry_date=lead(date_enlist),later=!is.na(next_entry_date),
      next_term=lead(contract_years),next_wage=lead(wage),next_schedule=lead(schedule_rate)) %>%
    ungroup() %>% filter(first) %>% select(.i,first,later,next_entry_date,next_term,next_wage,next_schedule)
  s <- left_join(s,dated,by=".i") %>% mutate(first=coalesce(first,FALSE))
  say("Spells=",nrow(s),"; persons=",n_distinct(s$person),"; dated firsts=",sum(s$first))
  s %>% select(-sn,-gn,-surname,-names_orig,-id,-row,-.i,-img)
}

# PUBLIC LOADER. build_sac() above documents how data/sac_eeh_spells.rds was made from
# the raw register (SAC final.xlsx), the private name-level review of southern-origin
# spells and the place maps. It needs those private inputs and is not run here.
# The released file is build_sac(original=TRUE) with names, identifiers and image
# references removed (the last line of build_sac drops them).
load_sac <- function(original=FALSE,say=message) {
  s <- readRDS("../../data/sac_eeh_spells.rds")
  say("Spells=",nrow(s),"; persons=",dplyr::n_distinct(s$person),"; dated firsts=",sum(s$first))
  s
}

fe_fit <- function(d,y,rhs="afr",terms="afr",fe="enlist_ym",method="CR2") {
  vars <- unique(c(y,all.vars(as.formula(paste("~",rhs))),fe,"afr","enlist_ym"))
  d <- d[complete.cases(d[,vars,drop=FALSE]) & ym_ok(d$enlist_ym),,drop=FALSE]
  d <- d[is.finite(d[[y]]),,drop=FALSE]
  d$.f <- factor(d[[fe]]); g <- factor(d$enlist_ym); n <- nrow(d); G <- nlevels(g)
  ans <- tibble(term=terms,n=n,afr_n=sum(d$afr),months=G,fe_cells=nlevels(d$.f),
    info_months=NA_integer_,estimate=NA_real_,se=NA_real_,df=NA_real_,p=NA_real_,status="not fitted")
  fail <- function(msg) mutate(ans,status=msg)
  if(!n) return(fail("empty sample"))
  yy <- d[[y]]
  if(sum((yy-ave(yy,d$.f))^2)<1e-12) return(fail("no within-cell outcome variation"))
  m <- lm(as.formula(paste(y,"~",rhs,if(nlevels(d$.f)>1L) "+ .f" else "")),d,na.action=na.fail)
  X <- model.matrix(m)
  if(m$rank<ncol(X)||any(!terms %in% colnames(X))) return(fail("rank deficient"))
  for(i in seq_along(terms)) {
    j <- match(terms[i],colnames(X)); v <- lm.fit(X[,-j,drop=FALSE],X[,j])$residuals
    ans$info_months[i] <- sum(rowsum(v^2,g)[,1]>1e-10*sum(v^2))
    ans$estimate[i] <- unname(coef(m)[j])
  }
  if(G<2||df.residual(m)<=0) return(mutate(ans,status="insufficient clusters or df"))
  if(method=="CR2") {
    ct <- tryCatch(clubSandwich::coef_test(m,vcov="CR2",cluster=g,coefs=terms,
                         test="Satterthwaite"),error=function(e) NULL)
    if(is.null(ct)) return(mutate(ans,status="CR2 unavailable"))
    j <- match(terms,rownames(ct))
    if(anyNA(j)) stop("Coefficient extraction failed")
    ans$se <- ct$SE[j]; ans$df <- ct$df_Satt[j]; ans$p <- ct$p_Satt[j]
  } else {
    stopifnot(method=="CR1")
    for(i in seq_along(terms)) {
      j <- match(terms[i],colnames(X)); v <- lm.fit(X[,-j,drop=FALSE],X[,j])$residuals
      ans$se[i] <- sqrt(G/(G-1)*(n-1)/df.residual(m)*sum(rowsum(v*resid(m),g)^2))/sum(v^2)
    }
    ans$df <- G-1; ans$p <- 2*pt(-abs(ans$estimate/ans$se),G-1)
  }
  weak <- ans$info_months<2L | !is.finite(ans$se) | ans$se<=1e-12 |
          !is.finite(ans$df) | !is.finite(ans$p)
  ans$status <- ifelse(weak,"insufficient independent variation","ok")
  ans$p[weak] <- NA_real_; ans
}
cell_contrasts <- function(d,y,cell) {
  d %>% filter(!is.na(.data[[cell]]),is.finite(.data[[y]]),afr %in% 0:1) %>%
    group_by(cell=.data[[cell]]) %>% summarise(a=sum(afr==1L),b=sum(afr==0L),
      delta=mean(.data[[y]][afr==1L])-mean(.data[[y]][afr==0L]),.groups="drop") %>%
    filter(a>0,b>0)
}
att_diff <- function(d,y,cell) {
  t <- cell_contrasts(d,y,cell)
  if(nrow(t)) weighted.mean(t$delta,t$a) else NA_real_
}
mixed_only <- function(d,cell) d %>% filter(!is.na(.data[[cell]])) %>%
  group_by(across(all_of(cell))) %>% filter(any(afr==1L),any(afr==0L)) %>% ungroup()
plain_gap <- function(d,y,fe="enlist_ym") {
  d <- d[is.finite(d[[y]]) & ym_ok(d$enlist_ym) & !is.na(d[[fe]]),,drop=FALSE]
  t <- cell_contrasts(d,y,fe); z <- fe_fit(d,y,fe=fe)
  b <- if(nrow(t)) weighted.mean(t$delta,as.double(t$a)*t$b/(t$a+t$b)) else NA_real_
  if(is.finite(b)&&is.finite(z$estimate)) stopifnot(abs(b-z$estimate)<1e-7)
  z$estimate <- b; z$att <- if(nrow(t)) weighted.mean(t$delta,t$a) else NA_real_
  z$mixed_cells <- nrow(t); z$mixed_n <- sum(t$a+t$b); z$mixed_afr <- sum(t$a)
  z$identifying_months <- n_distinct(d$enlist_ym[d[[fe]] %in% t$cell])
  if(!nrow(t)) z$status <- "no mixed cell"
  if(nrow(t)&&z$identifying_months<2L) z$status <- "one identifying month"
  if(z$status!="ok") z$df <- z$se <- z$p <- NA_real_
  half <- if(is.finite(z$df)&&z$df>0) qt(.975,z$df)*z$se else NA_real_
  z$ci_low <- b-half; z$ci_high <- b+half
  z
}

if(sys.nframe()==0L) {
  say <- start_run("10_setup"); s <- load_sac(TRUE,say)
  dc <- definition_counts(s); print(as.data.frame(dc),row.names=FALSE)
  csv(dc,"10_definitions")
  a <- s %>% group_by(afr,enlist_year) %>% summarise(spells=n(),first=sum(first),
    linked=sum(linked),form_n=sum(!is.na(short_form)),short_n=sum(short_form==1,na.rm=TRUE),
    short_share=avg(short_form),both_army=sum(!is.na(served_army_raw)&!is.na(served_army)),
    agree_n=sum(served_army_raw==served_army,na.rm=TRUE),
    agreement=avg(served_army_raw==served_army),.groups="drop")
  csv(a,"10_coverage")
  csv(count(s,afr,served_rule,served_army_raw,served_army),"10_service_agreement")
  csv(bind_rows(lapply(c("spell","afr","afr_j","boer"),function(v)
    count(s,status=.data[[v]],recruit_area,recruit_map_status,name="spells") %>%
      mutate(definition=v,.before=1))),"10_recruit_map_audit")
  csv(count(s,afr,signed_map_status,signed_region,name="spells"),"10_sign_map_audit")
}
