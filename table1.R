rm(list = ls())
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(writexl)
setwd(".")

df=read_excel('seamless_zt.xlsx')
df$start=ymd(str_sub(as.character(df[["首次公示信息日期"]]),1,10),truncated=2)

tr=as.character(df[["试验终止日期"]])
get_dt <- function(x){
if(is.na(x)||x==""||x=="未找到")return(NA_character_)
m=regmatches(x,regexpr("\\d{4}-\\d{2}-\\d{2}",x))
if(length(m)>0)return(m[1])
NA_character_}
df$td=ymd(sapply(tr,get_dt,USE.NAMES=F),truncated=2)

st=str_trim(as.character(df[["试验状态"]]))
df$tstat=as.integer(str_detect(st,"主动终止")|str_detect(st,"主动暂停"))

sub=df%>%filter(str_trim(Phase)%in%c("Phase I","Phase I/II","Phase II"))

cutoff=ymd("2026-01-01")
dd=as.numeric(difftime(sub$td,sub$start,units="days"))

for(k in 1:5){
sc=cutoff-years(k)
sub[[paste0("e",k)]]=0L
el=which(!is.na(sub$start)&sub$start<sc)
for(j in el){
if(sub$tstat[j]==1&&!is.na(dd[j])&&dd[j]<=k*365)
sub[[paste0("e",k)]][j]=1L}
}

res=list()
for(k in c(1,3,5)){
ec=paste0("e",k)
sc=cutoff-years(k)
for(ph in c("Phase I","Phase I/II","Phase II")){
d=sub%>%filter(str_trim(Phase)==ph&!is.na(start)&start<sc)
N=nrow(d);n=sum(d[[ec]],na.rm=T)
res[[length(res)+1]]=data.frame(ph=ph,yr=k,n=n,N=N,r=n/N,stringsAsFactors=F)}}

tbl=bind_rows(res)%>%pivot_wider(names_from=yr,values_from=c(n,N,r),names_glue="{.value}_{yr}y")
write_xlsx(tbl,"table1out.xlsx")

sc3=cutoff-years(3)
d3=sub%>%filter(!is.na(start)&start<sc3)
m3=matrix(0,nrow=3,ncol=2)
rownames(m3)=c("Phase I","Phase I/II","Phase II")
colnames(m3)=c("event","no_event")
for(j in 1:3){
ph=c("Phase I","Phase I/II","Phase II")[j]
dp=d3%>%filter(str_trim(Phase)==ph)
ev=sum(dp$e3,na.rm=T)
m3[j,]=c(ev,nrow(dp)-ev)}
chi3=chisq.test(m3)
cat(sprintf("chi-sq=%.2f, P=%.4f\n",chi3$statistic,chi3$p.value))
