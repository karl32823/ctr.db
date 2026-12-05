rm(list = ls())
library(readxl)
library(dplyr)
library(stringr)
library(lubridate)
library(writexl)
setwd(".")

df=read_excel('ana_classified.xlsx',sheet='Sheet5')
ph=str_trim(as.character(df[[13]]))
df3=df[ph=="Phase III",]

all_reg=as.character(df[[1]])
all_phase=as.character(df[[13]])
all_date=as.Date(as.POSIXct(df[[2]],tz='UTC'))
reg2ph=setNames(all_phase,all_reg)
reg2dt=setNames(all_date,all_reg)

parse_dt <- function(x){
if(is.null(x)||length(x)==0)return(as.Date(NA))
if(is.na(x))return(as.Date(NA))
if(inherits(x,'Date'))return(x)
if(inherits(x,'POSIXct'))return(as.Date(x))
if(is.numeric(x))return(as.Date(x,origin='1970-01-01'))
as.Date(NA)}

get_ctr <- function(x){
if(is.na(x))return(c())
x=as.character(x)
m=str_extract_all(x,"CTR\\d{8,}")[[1]]
unique(m)}

EXCL=c(
"Only a phase I predecessor",
"Phase I/II predecessor plus standalone phase II",
"Predecessor identifier not resolvable",
"Other ambiguous phase sequence")

results=list()
ttp3_1=c();ttp3_2=c()

for(i in 1:nrow(df3)){
reg=str_trim(as.character(df3[[i,1]]))
raw=as.character(df3[[i,18]])
ctrs=get_ctr(raw)

if(length(ctrs)==0){
if(str_detect(raw,"未找到|placeholder|N/A|NA|暂")){cat=EXCL[3]}
else{cat="Reported no predecessor"}
results[[length(results)+1]]=list(reg=reg,raw=raw,ctrs="",cat=cat,unmatched="",phases="")
ttp3_1=c(ttp3_1,NA);ttp3_2=c(ttp3_2,NA)
next}

iii_date=as.Date(as.POSIXct(df3[[i,2]],tz='UTC'))
unmatched=c()
matched_ph=c();matched_diffs=c()
matched_ph_detail=c();matched_diff_detail=c()

for(cid in ctrs){
cid_up=str_trim(toupper(cid))
if(cid_up%in%toupper(names(reg2ph))){
idx=which(toupper(names(reg2ph))==cid_up)[1]
pred_date=parse_dt(reg2dt[idx])
if(!is.na(iii_date)&&!is.na(pred_date)){
diff=as.numeric(difftime(iii_date,pred_date,units="days"))
if(diff>0){
ph_str=str_trim(reg2ph[idx])
matched_ph=c(matched_ph,ph_str)
matched_diffs=c(matched_diffs,diff)
matched_ph_detail=c(matched_ph_detail,ph_str)
matched_diff_detail=c(matched_diff_detail,diff)}}}
else{unmatched=c(unmatched,cid)}}

if(length(matched_ph)==0){cat=EXCL[3];ttp3_1=c(ttp3_1,NA);ttp3_2=c(ttp3_2,NA)}
else{
has_p1=any(str_detect(matched_ph,"Phase I$"))
has_p2=any(str_detect(matched_ph,"Phase II$"))
has_p12=any(str_detect(matched_ph,"Phase I/II"))

# calc time
t1=NA;t2=NA
if(has_p12&&!has_p2){
diffs_i_ii=matched_diffs[str_detect(matched_ph,"Phase I/II")]
if(length(diffs_i_ii)>0)t1=mean(diffs_i_ii)
cat="Included: Seamless"}
else if(has_p1&&has_p2){
diffs_i=matched_diffs[str_detect(matched_ph,"Phase I$")]
if(length(diffs_i)>0)t2=mean(diffs_i)
cat="Included: Conventional"}
else if(has_p1&&!has_p2&&!has_p12){cat=EXCL[1]}
else if(has_p12&&has_p2){cat=EXCL[2]}
else{cat=EXCL[4]}
ttp3_1=c(ttp3_1,t1);ttp3_2=c(ttp3_2,t2)}

results[[length(results)+1]]=list(
reg=reg,raw=raw,
ctrs=paste(ctrs,collapse=";"),cat=cat,
unmatched=paste(unmatched,collapse=";"),
phases=paste(matched_ph_detail,collapse=";"))

if(i%%200==0) print(paste0("processed ",i,"/",nrow(df3)))
}

result_df=data.frame(
registration_id=sapply(results,function(x)x$reg),
raw_predecessor_text=sapply(results,function(x)x$raw),
extracted_ctr_ids=sapply(results,function(x)x$ctrs),
category=sapply(results,function(x)x$cat),
unmatched_ctr_ids=sapply(results,function(x)x$unmatched),
resolved_phases=sapply(results,function(x)x$phases),
stringsAsFactors=F)

summary_df=result_df%>%group_by(category)%>%summarise(n=n())%>%mutate(pct=sprintf("%.1f%%",n/nrow(result_df)*100))

# t-test
x=ttp3_1;y=ttp3_2
n1=sum(!is.na(x));m1=mean(x,na.rm=T);s1=sd(x,na.rm=T)
n2=sum(!is.na(y));m2=mean(y,na.rm=T);s2=sd(y,na.rm=T)
tt=t.test(x,y)
diff=m1-m2
ttest_df=data.frame(
Group=c("Seamless","Conventional"),
n=c(n1,n2),mean=c(m1,m2),sd=c(s1,s2),
diff=c(diff,diff),
CI_lower=c(tt$conf.int[1],tt$conf.int[1]),
CI_upper=c(tt$conf.int[2],tt$conf.int[2]),
P=c(tt$p.value,tt$p.value))
cat(sprintf("Seamless:     n=%d, mean=%.1f, sd=%.1f\n",n1,m1,s1))
cat(sprintf("Conventional: n=%d, mean=%.1f, sd=%.1f\n",n2,m2,s2))
cat(sprintf("Mean diff: %.1f days\n95%% CI: %.1f to %.1f\nP = %.4f\n",diff,tt$conf.int[1],tt$conf.int[2],tt$p.value))

write_xlsx(list(summary=summary_df,details=result_df,ttest=ttest_df),"p3out.xlsx")
