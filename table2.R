rm(list = ls())
library(readxl)
library(dplyr)
library(stringr)
library(writexl)
setwd(".")

s1=read_excel('modality.xlsx',sheet='Sheet1')
s2=read_excel('modality.xlsx',sheet='Sheet2')
names(s1)=tolower(names(s1))
names(s2)=tolower(names(s2))

s1$yr=as.integer(str_extract(s1$year,"20\\d{2}"))
s2$yr=as.integer(str_extract(s2$year,"20\\d{2}"))
s1=s1%>%filter(yr>=2023,yr<=2025)
s2=s2%>%filter(yr>=2023,yr<=2025)

is_late <- function(p){
p=str_trim(as.character(p))
p%in%c("Phase III","Phase II/III")}
s1$late=is_late(s1$phase)
s2$late=is_late(s2$phase)

mods=c("SmallMol","IO","MsAbs","ADC")
labs=c("Small molecule","IO","MsAbs","ADCs")

do_tab <- function(df,sheet_nm,modcol){
mc=df[[modcol]]
df=df[tolower(mc)%in%tolower(mods),]
ns=c();Ns=c()
for(i in 1:4){
d=df[tolower(df[[modcol]])==tolower(mods[i]),]
Ns[i]=nrow(d);ns[i]=sum(d$late)}
list(n=ns,N=Ns)}

r_mn=do_tab(s1,"multinational","modality")
r_dm=do_tab(s2,"domestic","modality")

chiv=numeric(4);pv=numeric(4);orv=numeric(4);orlo=numeric(4);orhi=numeric(4)
for(i in 1:4){
nn1=r_mn$n[i];NN1=r_mn$N[i]
nn2=r_dm$n[i];NN2=r_dm$N[i]
m=matrix(c(nn1,NN1-nn1,nn2,NN2-nn2),nrow=2)
chi=chisq.test(m,correct=F)
or=(nn1*(NN2-nn2))/((NN1-nn1)*nn2)
se=sqrt(1/nn1+1/(NN1-nn1)+1/nn2+1/(NN2-nn2))
chiv[i]=round(chi$statistic,1)
pv[i]=chi$p.value
orv[i]=round(or,2)
orlo[i]=round(exp(log(or)-1.96*se),2)
orhi[i]=round(exp(log(or)+1.96*se),2)
}

mn_str=sprintf("%d/%d (%.1f)",r_mn$n,r_mn$N,r_mn$n/r_mn$N*100)
dm_str=sprintf("%d/%d (%.1f)",r_dm$n,r_dm$N,r_dm$n/r_dm$N*100)
pstr=ifelse(pv<0.0001,"< 0.0001",sprintf("%.4f",pv))
orstr=sprintf("%.2f (%.2f-%.2f)",orv,orlo,orhi)

tbl2=data.frame(Modality=labs,
Multinational=mn_str,Domestic=dm_str,
`chi2`=chiv,`P value`=pstr,
`OR (95% CI)`=orstr,check.names=F,stringsAsFactors=F)

write_xlsx(tbl2,"table2out.xlsx")
