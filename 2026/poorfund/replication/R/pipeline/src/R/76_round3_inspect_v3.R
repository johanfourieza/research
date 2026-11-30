local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round3_inspect_v3.R -- DIAGNOSTIC ONLY, not part of the run order
# =====================================================================================
# Purpose. Prints raw transcribed rows and panel lines for the cases the round-3
# verifier raised, so the build author could read them while writing rules. Writes
# nothing; no output depends on it. Run after a full build:
#   Rscript src/R/76_round3_inspect_v3.R
# Inputs: archive_v2 transcribed rows; output/data/v3/debtor_account_years_v3.csv,
# debtor_spells_v3.csv; verification/round3/r3_exit_sample_verdicts.csv.
# =====================================================================================
source('src/R/71_inventory_ledger_geometry_v3.R')
r<-load_rows_v3()
cat(r$cells_json[r$source_row_id=='kas_doc_0017:1:11'],'\n')
# Rows of the 1 January 1770 journal (kas_doc_0088), not parsed before round 3.
z<-r[r$document_id=='kas_doc_0088' & (r$row_index %in% c(3,6,25,40,61,727,729,730,731,733)),]
cat(paste(z$source_row_id,z$cells_json,collapse='\n'))
dd<-read_csv_v3(file.path(ledger_out,'debtor_account_years_v3.csv'))
# Minor fixes of the round-3 list: Rootenburgh 1750 (name variants 'ooten|oten|oden'),
# Marrais 1743 closing, Bota 1722 interest.
zz<-dd |> filter((year==1750 & grepl('ooten|oten|oden',raw_debtor_name)) | (year==1743 & grepl('Mar+ais',raw_debtor_name)) | (year==1722 & grepl('Bota',raw_debtor_name)))
cat('\nMINOR CHECKS\n',paste(zz$account_id,zz$raw_debtor_name,zz$checked_lines_json,collapse='\n'))
# Accounts behind specific rule changes, and Tennant 1802 (the Goetz -> Tennant
# "n partijen" transfer matched by amount).
zz<-dd |> filter(account_id %in% c('kas_doc_0020:1:211','kas_doc_0092:1:182','kas_doc_0115:1:300') | (year==1802 & grepl('Tennant',raw_debtor_name)))
cat('\nTARGET RULE CHECKS\n',paste(zz$account_id,zz$raw_debtor_name,zz$checked_lines_json,collapse='\n'))
ss<-read_csv_v3(file.path(ledger_out,'debtor_spells_v3.csv'))
vv<-read_csv_v3(file.path(ledger_out,'verification/round3/r3_exit_sample_verdicts.csv'))
# Current exit mode of each spell in the verifier's 60-spell exit sample.
cat('\nEXIT SAMPLE\n')
for(i in seq_len(nrow(vv))){ids<-strsplit(vv$source_account_ids[i],';',fixed=TRUE)[[1]];q<-ss[ss$spell_id %in% dd$spell_id[dd$account_id %in% ids],];cat(vv$i[i],vv$true_class[i],vv$last_year[i],paste(q$last_year,q$exit_mode,collapse='; '),'\n')}
# Residual cases, including Maria Oelofse 1808 (kas_doc_0121:1:307) and 1809
# (kas_doc_0122:1:200).
zz<-dd |> filter(account_id %in% c('kas_doc_0018:1:190','kas_doc_0090:1:241','kas_doc_0121:1:307','kas_doc_0122:1:200','kas_doc_0068:1:201'))
cat('\nRESIDUALS\n',paste(zz$account_id,zz$raw_debtor_name,zz$checked_lines_json,collapse='\n'))
