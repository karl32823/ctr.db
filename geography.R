rm(list = ls())
library(readxl)
library(dplyr)
library(stringr)
setwd(".")

df=read_excel('ana_classified.xlsx',sheet='Sheet5')
ctr_yr=as.integer(str_extract(as.character(df[[1]]),"20\\d{2}"))

provs=c('北京市','天津市','上海市','重庆市','河北省','山西省','辽宁省',
'吉林省','黑龙江省','江苏省','浙江省','安徽省','福建省','江西省','山东省',
'河南省','湖北省','湖南省','广东省','海南省','四川省','贵州省','云南省',
'陕西省','甘肃省','青海省','台湾省','内蒙古自治区','广西壮族自治区',
'西藏自治区','宁夏回族自治区','新疆维吾尔自治区')

count_inst <- function(df,yr_vec,prange){
pcnt=setNames(integer(length(provs)),provs)
idx=which(yr_vec>=prange[1]&yr_vec<=prange[2])
for(i in idx){
seen=list()
for(k in 1:200){
pcol=paste0('参加机构所在省份',k)
icol=paste0('参加机构名称',k)
if(!pcol%in%names(df)||!icol%in%names(df))next
p=str_trim(as.character(df[[i,pcol]]))
inst=str_trim(as.character(df[[i,icol]]))
if(is.na(p)||is.na(inst)||p==''||inst=='')next
if(!p%in%provs)next
if(is.null(seen[[p]]))seen[[p]]=character(0)
if(!inst%in%seen[[p]])seen[[p]]=c(seen[[p]],inst)
}
for(p in names(seen))pcnt[p]=pcnt[p]+length(seen[[p]])
}
pcnt}

c1=count_inst(df,ctr_yr,c(2014,2019))
c2=count_inst(df,ctr_yr,c(2020,2025))

result=data.frame(province=provs,n1=c1,n2=c2,stringsAsFactors=F)
total1=sum(c1);total2=sum(c2)
result$share1=result$n1/total1*100
result$share2=result$n2/total2*100
result$diff=result$share2-result$share1

gini <- function(x){
x=sort(x);n=length(x)
c=cumsum(x)
(n+1-2*sum(c)/c[n])/n}
g1=gini(result$n1);g2=gini(result$n2)
cat(sprintf("Gini: %.3f -> %.3f\n",g1,g2))

top_up=head(result%>%arrange(desc(diff)),5)
for(i in 1:5)cat(sprintf("%s: +%.1f pp\n",top_up$province[i],top_up$diff[i]))

top_dn=head(result%>%arrange(diff),5)
for(i in 1:5)cat(sprintf("%s: %.1f pp\n",top_dn$province[i],top_dn$diff[i]))
