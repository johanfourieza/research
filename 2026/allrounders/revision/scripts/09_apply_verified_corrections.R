# Apply individually documented scorecard corrections to staged copies. Each replacement checks
# the expected old value and records the evidence, making the resulting totals auditable.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/lookup_09.rds (private)
#   - data/staging/source_county.rds
#   - data/staging/source_odis.rds
#   - data/staging/source_sheffield.rds
#   - data/staging/source_t20is.rds
#   - data/staging/source_tests.rds
#   - scripts/revision_common.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/correction_ledger_v3.csv
#   - audit/execution/correction_totals_v3.csv
#   - data/corrected/source_county.rds
#   - data/corrected/source_odis.rds
#   - data/corrected/source_sheffield.rds
#   - data/corrected/source_t20is.rds
#   - data/corrected/source_tests.rds
# Run order: run_replication.R source; position and arguments are fixed in config/run_order.csv.
# Run time: No elapsed timer is retained for this source-stage module; allow several minutes from local prepared inputs (estimate).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub("^--file=", "", commandArgs(FALSE)[grepl("^--file=", commandArgs(FALSE))])), "revision_common.R"))
lookup <- readRDS(file.path(revision_dir,'config/lookup_09.rds'))
ledger<-list();totals<-list()
# Append the supplied old/new field values, affected rows and documentary evidence to the
# correction ledger.
record<-function(id,comp,table,match_id,field,old,new,source,reason,n=1L) {
 ledger[[length(ledger)+1L]]<<-data.table(correction_id=id,comp,table,match_id,field,old=as.character(old),new=as.character(new),
 source,reason,affected_rows=n,verification="Source adjudication",date="2026-10-08")
}
# Evidence is indexed in the private correction inputs.
# Use a separate competition sample so role thresholds and output scales are never pooled across
# formats.
for(comp in names(configs)) {
 x<-readRDS(file.path(revision_dir,"data/staging",paste0("source_",comp,".rds")))
 before<-c(bat_rows=nrow(x$batting),bat_runs=sum(x$batting$score),bowl_rows=nrow(x$bowling),
   balls=sum(x$bowling$overs*x$bowling$balls_per_over+x$bowling$extraballs),conceded=sum(x$bowling$runs),wickets=sum(x$bowling$wickets),players=uniqueN(x$players$player))
 # Locate one player within a match and insert the documented batting row only after checking its
 # identity and absence.
 insert_bat<-function(id,mid,team,inn,pattern,pos,score,ref,extra=list()) {
   who<-unique(x$players[match_id==mid & teams==team & grepl(pattern,player),player])
   stopifnot(length(who)==1)
   present<-x$batting[match_id==mid & teams==team & innings==inn & batter==who]
   if(nrow(present)) {print(present);stop("Insertion conflicts with existing row: ",id)}
   row<-x$batting[NA_integer_]
   values<-c(list(match_id=mid,teams=team,innings=inn,player=pos,batter=who,howout="not out",score=score,out=0L,
     source_file=paste0("revision_overlay:",id),source_row=NA_integer_,vintage="verified_overlay"),extra)
   for(v in names(values))set(row,j=v,value=values[[v]])
   x$batting<<-rbind(x$batting,row,fill=TRUE)
   record(id,comp,"batting",mid,"row",NA,paste0(who,";position=",pos,";score=",score,";out=0"),ref,"Independently verified missing not-out innings")
 }
 # Check the expected old values, record the evidence, and replace the selected source field in
 # the corrected copy.
 replace_field<-function(id,tab,idx,field,expected,value,ref,reason) {
   stopifnot(length(idx)>0,all(x[[tab]][[field]][idx]==expected))
   mids<-paste(unique(x[[tab]]$match_id[idx]),collapse=";")
   record(id,comp,tab,mids,field,expected,value,ref,reason,length(idx))
   set(x[[tab]],i=idx,j=field,value=value)
 }
 if(comp=="county") {
   ref<-lookup$fields[[1]]
   idx<-which(x$batting$match_id==lookup$fields[[2]] & x$batting$innings==2 & grepl(lookup$fields[[3]],x$batting$batter))
   replace_field("C014","batting",idx,"bowler",provider_identity(lookup$fields[[4]], lookup$fields[[5]]),provider_identity(lookup$fields[[6]], lookup$fields[[7]]),ref,lookup$fields[[8]])
   idx<-which(x$batting$match_id==lookup$fields[[9]] & x$batting$innings==2 & grepl(lookup$fields[[10]],x$batting$batter))
   replace_field("C014","batting",idx,"bowler",provider_identity(lookup$fields[[11]], lookup$fields[[12]]),provider_identity(lookup$fields[[13]], lookup$fields[[14]]),ref,lookup$fields[[15]])
   insert_bat("C001",lookup$fields[[16]],lookup$fields[[17]],lookup$fields[[18]],lookup$fields[[19]],lookup$fields[[20]],lookup$fields[[21]],lookup$evidence[[1]])
   idx<-which(x$batting$match_id==lookup$fields[[22]] & x$batting$teams==1 & x$batting$innings==2 & x$batting$player==4)
   replace_field("C002","batting",idx,"batter",provider_identity(lookup$fields[[23]], lookup$fields[[24]]),provider_identity(lookup$fields[[25]], lookup$fields[[26]]),lookup$evidence[[2]],lookup$fields[[27]])
   insert_bat("C002",lookup$fields[[28]],lookup$fields[[29]],lookup$fields[[30]],lookup$fields[[31]],lookup$fields[[32]],lookup$fields[[33]],lookup$evidence[[2]])
   insert_bat("C003",lookup$fields[[34]],lookup$fields[[35]],lookup$fields[[36]],lookup$fields[[37]],lookup$fields[[38]],lookup$fields[[39]],lookup$evidence[[3]])
   insert_bat("C004",lookup$fields[[40]],lookup$fields[[41]],lookup$fields[[42]],lookup$fields[[43]],lookup$fields[[44]],lookup$fields[[45]],lookup$evidence[[4]],list(fours=lookup$fields[[46]],sixes=lookup$fields[[47]],ballsfaced=lookup$fields[[48]],time=lookup$fields[[49]]))
   mid<-lookup$fields[[50]];who<-x$players[match_id==mid & grepl(lookup$fields[[51]],player),player]
   stopifnot(length(who)==1,nrow(x$bowling[match_id==mid & bowler==who & innings==2])==0)
   row<-x$bowling[NA_integer_]
   vals<-list(match_id=mid,balls_per_over=lookup$fields[[52]],teams=lookup$fields[[53]],innings=lookup$fields[[54]],player=lookup$fields[[55]],bowler=who,overs=lookup$fields[[56]],maidens=lookup$fields[[57]],runs=lookup$fields[[58]],wickets=lookup$fields[[59]],
     extraballs=lookup$fields[[60]],noballs=lookup$fields[[61]],wides=lookup$fields[[62]],hat_trick=lookup$fields[[63]],source_file="revision_overlay:C005",source_row=lookup$fields[[64]],vintage="verified_overlay")
   for(v in names(vals))set(row,j=v,value=vals[[v]])
   x$bowling<-rbind(x$bowling,row,fill=TRUE)
   record("C005",comp,"bowling",mid,"row",NA,paste0(who,";overs=4;balls=24;runs=26;wickets=0"),lookup$evidence[[4]],"Replacement player's entire bowling spell omitted")
   idx<-which(x$batting$match_id==lookup$fields[[65]] & x$batting$innings==2 & grepl(lookup$fields[[66]],x$batting$batter))
   replace_field("C006","batting",idx,"bowler",provider_identity(lookup$fields[[67]], lookup$fields[[68]]),provider_identity(lookup$fields[[69]], lookup$fields[[70]]),lookup$evidence[[6]],"Dismissal attribution conflicts with independently verified bowling card")
   idx<-which(x$batting$match_id==lookup$fields[[71]] & x$batting$innings==2 & grepl(lookup$fields[[72]],x$batting$batter))
   replace_field("C007","batting",idx,"bowler",provider_identity(lookup$fields[[73]], lookup$fields[[74]]),provider_identity(lookup$fields[[75]], lookup$fields[[76]]),lookup$evidence[[7]],"Wicketkeeper was incorrectly named as dismissing bowler")
 }
 if(comp=="odis") {
   insert_bat("C008",lookup$fields[[77]],lookup$fields[[78]],lookup$fields[[79]],lookup$fields[[80]],lookup$fields[[81]],lookup$fields[[82]],lookup$evidence[[5]])
   # Scope identity repair to line-ups actually representing New Zealand. Do not globally rename the Pakistani player.
   nt<-unique(x$teams[team=="New Zealand",.(match_id,teams)])
   old<-provider_identity(lookup$fields[[83]], lookup$fields[[84]]);new<-provider_identity(lookup$fields[[85]], lookup$fields[[86]])
   affected<-merge(x$players[player==old],nt,by=c("match_id","teams"))$match_id
   stopifnot(length(affected)>0)
   identity_fields<-c("player","batter","bowler","fielder","captain","wicketkeeper","player1_of_match","player2_of_match","playeclassification_of_match","player4_of_match")
   for(tab in names(x))for(v in intersect(identity_fields,names(x[[tab]]))) {
     if(!is.character(x[[tab]][[v]]))next
     idx<-which(x[[tab]]$match_id%in%affected & x[[tab]][[v]]==old)
     if(length(idx))replace_field("C009",tab,idx,v,old,new,lookup$evidence[[9]],"Split New Zealand all-rounder from Pakistani bowler; match/team-scoped identity correction")
   }
   idx<-which(x$players$match_id%in%affected & x$players$player==new)
   set(x$players,i=idx,j="birth_date",value=as.IDate(lookup$fields[[87]]))
   # Birth/style are identity-specific; copying the Pakistani player's metadata would preserve the collision.
   vals<-list(rh_bat=lookup$fields[[88]],lh_bat=lookup$fields[[89]],rh_bowl=lookup$fields[[90]],lh_bowl=lookup$fields[[91]],fast=lookup$fields[[92]],fast_medium=lookup$fields[[93]],medium_fast=lookup$fields[[94]],medium=lookup$fields[[95]],slow_medium=lookup$fields[[96]],lob=lookup$fields[[97]],seam=lookup$fields[[98]],off_break=lookup$fields[[99]],leg_break=lookup$fields[[100]],googly=lookup$fields[[101]])
   record("C009",comp,"players",paste(affected,collapse=";"),"birth_date",lookup$fields[[102]],lookup$fields[[103]],lookup$evidence[[9]],"Correct date for distinct New Zealand identity",length(idx))
   for(v in names(vals)) {
     oldv<-paste(unique(x$players[[v]][idx]),collapse=";")
     if(!all(x$players[[v]][idx]==vals[[v]]))record("C009",comp,"players",paste(affected,collapse=";"),v,oldv,vals[[v]],lookup$evidence[[9]],"Metadata belong to corrected New Zealand identity",length(idx))
     set(x$players,i=idx,j=v,value=vals[[v]])
   }
 }
 if(comp=="t20is") {
   insert_bat("C013",lookup$fields[[104]],lookup$fields[[105]],lookup$fields[[106]],lookup$fields[[107]],lookup$fields[[108]],lookup$fields[[109]],lookup$fields[[110]])
   idx<-which(x$batting$match_id==lookup$fields[[111]] & x$batting$bowler==provider_identity(lookup$fields[[112]], lookup$fields[[113]]))
   replace_field("C010","batting",idx,"bowler",provider_identity(lookup$fields[[114]], lookup$fields[[115]]),provider_identity(lookup$fields[[116]], lookup$fields[[117]]),lookup$evidence[[8]],lookup$fields[[118]])
 }
 # Keep repertoire classification distinct from a fabricated match-level delivery style.
 x$players[,style_override:=NA_character_]
 idx<-which(grepl(lookup$fields[[119]],x$players$player))
 if(length(idx)) {
   set(x$players,i=idx,j="style_override",value="mixed")
   record("C011",comp,"players",lookup$fields[[120]],"style_override",NA,"mixed",lookup$evidence[[11]],"Career repertoire override only; does not assert style used in each match",length(idx))
 }
 idx<-which(grepl(lookup$fields[[121]],x$players$player) & as.character(x$players$death_date)==lookup$fields[[122]])
 if(length(idx)) {
   set(x$players,i=idx,j="death_date",value=as.IDate(lookup$fields[[123]]))
   record("C012",comp,"players",lookup$fields[[124]],"death_date",lookup$fields[[125]],lookup$fields[[126]],lookup$evidence[[10]],"Death year independently verified against CSA and ICC",length(idx))
 }
 assert_unique(x$players,c("match_id","player"),paste(comp,"corrected line-up"))
 assert_unique(x$batting,c("match_id","teams","innings","batter"),paste(comp,"corrected batting"))
 assert_unique(x$bowling,c("match_id","teams","innings","bowler"),paste(comp,"corrected bowling"))
 after<-c(bat_rows=nrow(x$batting),bat_runs=sum(x$batting$score),bowl_rows=nrow(x$bowling),
   balls=sum(x$bowling$overs*x$bowling$balls_per_over+x$bowling$extraballs),conceded=sum(x$bowling$runs),wickets=sum(x$bowling$wickets),players=uniqueN(x$players$player))
 totals[[comp]]<-data.table(comp,field=names(before),original=unname(before),corrected=unname(after),delta=unname(after-before))
 saveRDS(x,file.path(revision_dir,"data/corrected",paste0("source_",comp,".rds")),compress="gzip")
 cat(comp,"verified correction overlay applied\n")
}
write_audit(rbindlist(ledger,fill=TRUE),"correction_ledger_v3")
write_audit(rbindlist(totals),"correction_totals_v3")
cat("Corrected source copies are provisional; the analysis gate is still closed.\n")
