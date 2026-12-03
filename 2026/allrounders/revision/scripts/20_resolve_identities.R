# Apply evidence-backed identity corrections within explicitly identified competitions and
# matches. Write a ledger of changed appearances so corrected career boundaries can be traced
# to their source records.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - data/corrected/source_county.rds
#   - data/corrected/source_odis.rds
#   - data/corrected/source_sheffield.rds
#   - data/corrected/source_t20is.rds
#   - data/corrected/source_tests.rds
#   - scripts/revision_common.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/identity_corrected_appearances.csv
#   - audit/execution/identity_correction_ledger.csv
#   - config/cleared_identity_keys.csv
#   - config/verified_identity_rules.csv
#   - data/corrected/source_county.rds
#   - data/corrected/source_odis.rds
#   - data/corrected/source_sheffield.rds
#   - data/corrected/source_t20is.rds
#   - data/corrected/source_tests.rds
# Run order: run_replication.R source; position and arguments are fixed in config/run_order.csv.
# Run time: No elapsed timer is retained for this source-stage module; allow several minutes from local prepared inputs (estimate).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'revision_common.R'))
setDTthreads(2)
rules<-rbindlist(list(
 data.table(id='I008',old=provider_identity('Robinson, RT', '1940-9-15'),new=provider_identity('Robinson, RT', '1958-11-21'),team='Nottinghamshire',url='https://www.trentbridge.co.uk/trentbridge/history/players/tim-robinson.html'),
 data.table(id='I001',old=provider_identity('Pretorius, D', '1977-12-6'),new=provider_identity('Pretorius, D', '1989-3-29'),team='Northamptonshire',url='https://nccc.co.uk/news/wakely-pretorius-and-sanderson-extend-dominance/'),
 data.table(id='I002',old=provider_identity('Saini, N', '1988-10-28'),new=provider_identity('Saini, N', '1992-11-23'),team=c('Kent','Worcestershire'),url='https://www.kentcricket.co.uk/profile/navdeep-saini/'),
 data.table(id='I003',old=provider_identity('Patel, AR', '1994-7-31'),new=provider_identity('Patel, AR', '1994-1-20'),team='Durham',url='https://www.durhamcricket.co.uk/news-and-media/lees-patel-set-for-durham-debuts/'),
 data.table(id='I004',old=provider_identity('Sandhu, GS', '1992-3-24'),new=provider_identity('Sandhu, GS', '1993-6-14'),team='Sussex',url='https://sussexcricket.co.uk/news/durham-vs-sussex;https://www.cricket.com.au/players/CA%3A1048/gurinder-sandhu'),
 data.table(id='I005a',old=provider_identity('Haider Ali', '0-0-0'),new=provider_identity('Haider Ali', '2000-10-2'),team=c('Pakistan','Derbyshire'),url='https://www.pcb.com.pk/player/haider-ali-46727.html'),
 data.table(id='I005b',old=provider_identity('Haider Ali', '0-0-0'),new=provider_identity('Haider Ali', '1994-7-5'),team='United Arab Emirates',url='https://www.pcb.com.pk/player-detail.php?action=view_profile&player_id=39799;https://www.icc-cricket.com/rankings/70196/haider-ali'),
 data.table(id='I006',old=provider_identity('Yasir Ali', '1996-3-6'),new=provider_identity('Yasir Ali (Sp)', '1991-12-9'),team='Spain',url='https://www.cricketspain.es/es-es/team/yasir-ali'),
 data.table(id='I007',old=provider_identity('Usman Khan', '1995-5-10'),new=provider_identity('Usman Khan (Fr)', '1990-10-6'),team='France',url='https://www.pcb.com.pk/player/usman-khan-47987.html;https://www.francecricket.com/wp-content/uploads/EDF-MAS-2021.pdf;https://www.icc-cricket.com/rankings/86975/usman-khan')
))
fwrite(rules,file.path(revision_dir,'config/verified_identity_rules.csv'))
allsource<-lapply(names(configs),function(comp)readRDS(file.path(revision_dir,'data/corrected',paste0('source_',comp,'.rds'))));names(allsource)<-names(configs)
metadata<-rbindlist(lapply(allsource,function(x)x$players),fill=TRUE)
fields<-c('birth_date','death_date','rh_bat','lh_bat','rh_bowl','lh_bowl','fast','fast_medium','medium_fast','medium','slow_medium','seam','lob','off_break','leg_break','googly','style_override')
ledger<-list();changes<-list()
# Use a separate competition sample so role thresholds and output scales are never pooled across
# formats.
for(comp in names(configs)) {
 x<-allsource[[comp]]
 for(i in seq_len(nrow(rules))) {
  rule<-rules[i];lineup<-merge(x$players[player==rule$old],unique(x$teams[team==rule$team,.(match_id,teams)]),by=c('match_id','teams'))
  mids<-unique(lineup$match_id);if(!length(mids))next
  stopifnot(all(x$players[match_id%in%mids & player==rule$old,.N,by=match_id]$N==1))
  for(tab in names(x))for(v in intersect(c('player','batter','bowler','fielder','captain','wicketkeeper','player1_of_match','player2_of_match','playeclassification_of_match','player4_of_match'),names(x[[tab]]))) {
   if(!is.character(x[[tab]][[v]]))next
   idx<-which(x[[tab]]$match_id%in%mids & x[[tab]][[v]]==rule$old)
   if(length(idx)){set(x[[tab]],idx,v,rule$new);ledger[[length(ledger)+1L]]<-data.table(id=rule$id,comp,table=tab,field=v,n=length(idx),old=rule$old,new=rule$new,team=rule$team,url=rule$url)}
  }
  idx<-which(x$players$match_id%in%mids & x$players$player==rule$new)
  donor<-metadata[player==rule$new]
  for(v in intersect(fields,names(x$players))) {
   # Copy identity-specific existing metadata only where unanimous; unused in models.
   vals<-if(nrow(donor))unique(donor[[v]])else NULL
   val<-if(length(vals)==1)vals else NA
   set(x$players,idx,v,val)
  }
  if(rule$id=='I005a')set(x$players,idx,'birth_date',as.IDate('2000-10-02'))
  changes[[length(changes)+1L]]<-data.table(comp,match_id=mids,old=rule$old,new=rule$new,id=rule$id)
 }
 stopifnot(!anyDuplicated(x$players,by=c('match_id','player')))
 saveRDS(x,file.path(revision_dir,'data/corrected',paste0('source_',comp,'.rds')))
}
expected_counts<-c(I001=1L,I002=3L,I003=4L,I004=4L,I005a=47L,I005b=16L,I006=16L,I007=12L,I008=180L)
observed_counts<-rbindlist(changes)[,.N,by=id]
stopifnot(setequal(observed_counts$id,names(expected_counts)),all(observed_counts$N==expected_counts[observed_counts$id]))
write_audit(rbindlist(ledger),'identity_correction_ledger')
write_audit(rbindlist(changes),'identity_corrected_appearances')
fwrite(data.table(player=unique(c(rules$old,rules$new))),file.path(revision_dir,'config/cleared_identity_keys.csv'))
cat('Applied',uniqueN(rbindlist(ledger)$id),'scoped identity rules\n')
