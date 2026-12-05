rm(list = ls())
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(writexl)
setwd(".")

df=read_excel('ana_classified.xlsx',sheet='Sheet5')

df$year=as.integer(str_extract(as.character(df[[1]]),"20\\d{2}"))
annual=df%>%filter(!is.na(year))%>%group_by(year)%>%summarise(n=n())

ph=str_trim(as.character(df[[13]]))
df$phase=ph
annual_phase=df%>%filter(!is.na(year))%>%group_by(year,phase)%>%summarise(n=n())%>%pivot_wider(names_from=phase,values_from=n,values_fill=0)

name_map=c(
"AstraZeneca AB"="阿斯利康","AstraZeneca"="阿斯利康",
"Novartis"="诺华","Pfizer"="辉瑞","Roche"="罗氏",
"MSD"="默沙东","BMS"="百时美施贵宝","Eli Lilly"="礼来",
"Sanofi"="赛诺菲","Bayer"="拜耳","Johnson & Johnson"="强生",
"GSK"="葛兰素史克","Boehringer Ingelheim"="勃林格殷格翰",
"Merck KGaA"="默克","AbbVie"="艾伯维","Takeda"="武田",
"Amgen"="安进","Gilead"="吉利德","Celgene"="新基","Janssen"="杨森")

raw_name=as.character(df[[3]])
fix_name <- function(x){
if(is.na(x)||x=="")return(NA)
x=str_trim(x)
if(x%in%names(name_map))return(name_map[x])
for(k in names(name_map)){
if(str_detect(tolower(x),tolower(k)))return(name_map[k])}
return(x)}

df$标准化名称=sapply(raw_name,fix_name)

write_xlsx(list(sponsor=df,annual=annual,annual_phase=annual_phase),'prepareout.xlsx')
