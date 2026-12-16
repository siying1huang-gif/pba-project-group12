# Optional: rebuild the compact CSV from the original Scorecard release.
args <- commandArgs(trailingOnly=TRUE); stopifnot(length(args)==1)
library(readr); library(dplyr)
fields <- c('PCIP52','PCIP51','PCIP42','PCIP26','PCIP13','PCIP50','PCIP14','PCIP11')
cols <- c('UNITID','INSTNM','PREDDEG','CONTROL','PCTPELL','MD_EARN_WNE_P10','SAT_AVG',fields)
x <- read_csv(args[1],col_select=all_of(cols),na=c('','NA','NULL','PS','PrivacySuppressed'),show_col_types=FALSE)
d <- x |> filter(PREDDEG==3,CONTROL %in% c(1,2)) |> filter(if_all(all_of(c('PCTPELL','MD_EARN_WNE_P10',fields)),~!is.na(.)))
stopifnot(nrow(d)==1660,!anyDuplicated(d$UNITID)); dir.create('data/processed',recursive=TRUE,showWarnings=FALSE); write_csv(d[,cols],'data/processed/colleges.csv',na='')
