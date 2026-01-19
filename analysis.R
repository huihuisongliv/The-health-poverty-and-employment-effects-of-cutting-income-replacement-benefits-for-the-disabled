# packageurl <- "https://cran.r-project.org/src/contrib/Archive/marginaleffects/marginaleffects_0.25.0.tar.gz"
# install.packages(packageurl, repos=NULL, type="source")


library(data.table)
library(tidyverse)
library(modi)
library(fixest)
library(ggeffects)
library(cowplot)
library(marginaleffects)
rm(list=ls())
# 
# setwd("C:/Users/pmcha/OneDrive - The University of Liverpool/Health Inequalities Policy Research Team - HIPR_0011_esa_cut")

load("./data/indresphh.RData")

#  poverty trend by disability status
#  
#  
# 
table(indresphh$year, indresphh$wave, useNA = "ifany")
indresphh[, dep_risk:=fifelse(sf12mcs_dv<50,1,0)]
indresphh[, nonemp:=fifelse(emp==0, 1,0)]
indresphh[, lab2:=paste0(min(year, na.rm=T), "-", max(year, na.rm=T)), by=.(wave)]
lab3<-unique(indresphh[order(wave)]$lab2)
lev3<-unique(indresphh[order(wave)]$wave)
indresphh[, wave_years:=factor(wave, levels=lev3, labels=lab3)]
table(indresphh$wave,indresphh$wave_years)
indresphh<-indresphh[age_dv>17 & age_dv<65]
indresphh[is.na(year)==T, year:=as.numeric(substr(as.character(wave_years, 1,4)))+1]
table(indresphh$year, indresphh$wave, useNA = "ifany")
options(scipen = 99)
indresphh[, degree:=as.numeric(hiqual_dv<3)]

#  poverty of those just transitions out of employment with disability
# indresphh[, after:=as.numeric(wave>7)]
 indresphh[, after:=as.numeric(year>=2016)]
indresphh[order(wave), con_wave:=wave-shift(wave, n=1L), by=.(pidp)]
indresphh[order(wave), bw_year:=year-shift(year, n=1L), by=.(pidp)]
table(indresphh$bw_year, indresphh$con_wave)
indresphh[order(wave), lag_dep_risk:=shift(dep_risk, n=1L), by=.(pidp)]
indresphh[order(wave), lag_ltc:=shift(ltc, n=1L), by=.(pidp)]
indresphh[order(wave), lag_emp:=shift(emp, n=1L), by=.(pidp)]

# limit to pre panddemic
indresphh<-indresphh[year<2020]

indresphh<-indresphh[sex_dv>0]
indresphh<-indresphh[lwt>0]

#  LTC 40%
#  
var<-"lag_ltc"
labs=c("Without LTC/Disability", "With LTC/Disability")
data<-indresphh[is.na(get(var))==F & lag_emp==1 & is.na(degree)==F]

data[, var:=get(var)]

plot_data<-na.omit(data[, list(pov40=weighted.mean(pov40, w=lwt, na.rm=T)), by=.(nonemp, var, year)])

plot_data[, nonemp:=factor(nonemp, labels = c("Remained in employment", "Left employment"))]
plot2<-ggplot(data=plot_data, aes(x=year, y=pov40*100, group=as.factor(var), color=as.factor(var)))+geom_line()+labs(x="yesr", y="risk of poverty (40% median)")+scale_x_continuous("Year", breaks = c(2010:2019))+
  scale_color_brewer("", labels=labs, type = "qual", palette=2)+theme_minimal()+facet_wrap(nonemp~.)+theme(legend.position = "bottom", axis.text.x = element_text(angle = 45))+geom_vline(xintercept = 2016, color="red")
plot2
plot2
ggsave("./results/pov.png", height = 4, width = 8)


m1<-feglm(pov40~nonemp*after*var + age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1)

#  check parallel trends 
m1a<-feglm(pov40~nonemp*var*year + age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data[after==0], weights =data[after==0]$lwt, panel.id = "pidp")
summary(m1a)
res_m1a <- broom::tidy(m1a) %>%
  mutate(
    estimate = round(estimate, 2),
    std.error = round(std.error, 2),
    statistic = round(statistic, 2),
    p.value = round(p.value, 2)
  )
fwrite(res_m1a, "./results/pov1.csv")


ddd <- avg_comparisons(
  m1,
  newdata = "mean", 
  variables = "nonemp",
  by = c("after", "var"),
)

# derive DiD
ddd <- avg_comparisons(
  m1,
  newdata = "mean", 
  variables = "nonemp",
  by = c("after", "var"),
  comparison = "difference",
  hypothesis = "((b4 - b2) - (b3 - b1))=0"
)

print(ddd)

res1<-as.data.table(ddd)
res1[, res:="Poverty risk in LTC exiting employment"]

#  Effect of policy on Common Mental Disorder risk of those existing employment with LTC
#  

data<-indresphh[ lag_dep_risk==0 & lag_emp==1  & is.na(dep_risk)==F & lag_ltc==1]

plot_data<-na.omit(data[, list(dep_risk=weighted.mean(dep_risk, w=lwt, na.rm=T)), by=.(nonemp, year)])

plot_data[, nonemp:=factor(nonemp, labels = c("Remained in employment", "Left employment"))]
plot2<-ggplot(data=plot_data, aes(x=year, y=dep_risk*100, group=as.factor(nonemp), color=as.factor(nonemp)))+geom_line()+labs(x="year", y="Incidence of Common Mental Disorder")+scale_x_continuous("Year", breaks = c(2010:2019))+
  scale_color_brewer("", type = "qual", palette=2)+theme_minimal()+theme(legend.position = "bottom", axis.text.x = element_text(angle = 45))+geom_vline(xintercept = 2016, color="red")
plot2
plot2
ggsave("./results/dep.png", height = 4, width = 8)


m1<-feglm(dep_risk~nonemp*after + age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1)

#  check parallel trends 
m1a<-feglm(dep_risk~nonemp*year + age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data[after==0], weights =data[after==0]$lwt
, panel.id = "pidp")
summary(m1a)
res_m1a <- broom::tidy(m1a) %>%
  mutate(
    estimate = round(estimate, 2),
    std.error = round(std.error, 2),
    statistic = round(statistic, 2),
    p.value = round(p.value, 2)
  )
fwrite(res_m1a, "./results/dep1.csv")


#  derive DiD
did <- avg_comparisons(
  m1,
  newdata = "mean", 
  variables = "nonemp",
  by = c("after"),
  comparison = "difference", 
  hypothesis = "b2-b1=0"
)

res2<-as.data.table(did)
res2[, res:="Incidence of CMD amongst LTC leaving employment"]


#  Effect of policy on employment entrance
#  

data<-indresphh[lag_emp==0 ]


plot_data<-na.omit(data[, list(emp=weighted.mean(emp, w=lwt, na.rm=T)), by=.(lag_ltc, year)])

plot2<-ggplot(data=plot_data, aes(x=year, y=emp*100, group=as.factor(lag_ltc), color=as.factor(lag_ltc)))+geom_line()+labs(x="year", y="% entering employment")+scale_x_continuous("Year", breaks = c(2010:2019))+
  scale_color_brewer("", labels=labs, type = "qual", palette=2)+theme_minimal()+theme(legend.position = "bottom", axis.text.x = element_text(angle = 45))+geom_vline(xintercept = 2016, color="red")
plot2
plot2
ggsave("./results/emp1.png", height = 4, width = 8)

m1<-feglm(emp~lag_ltc*after+ age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1)

#  check parallel trends 
m1a<-feglm(emp~lag_ltc*year+ age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data[after==0], weights =data[after==0]$lwt, panel.id = "pidp")
summary(m1a)
res_m1a <- broom::tidy(m1a) %>%
  mutate(
    estimate = round(estimate, 2),
    std.error = round(std.error, 2),
    statistic = round(statistic, 2),
    p.value = round(p.value, 2)
  )
fwrite(res_m1a, "./results/emp1.csv")

# derive DiD
did <- avg_comparisons(
  m1,
  newdata = "mean", 
  variables = "lag_ltc",
  by = c("after"),
  comparison = "difference", 
  hypothesis = "b2-b1=0"
)

res3<-as.data.table(did) 
res3[, res:="LTC entering employment"]


#  exiting employment
data<-indresphh[lag_emp==1 ]


plot_data<-na.omit(data[, list(nonemp=weighted.mean(nonemp, w=lwt, na.rm=T)), by=.(lag_ltc, year)])
plot2<-ggplot(data=plot_data, aes(x=year, y=nonemp*100, group=as.factor(lag_ltc), color=as.factor(lag_ltc)))+geom_line()+labs(x="year", y="% exiting employment")+scale_x_continuous("Year", breaks = c(2010:2019))+
  scale_color_brewer("", labels=labs, type = "qual", palette=2)+theme_minimal()+theme(legend.position = "bottom", axis.text.x = element_text(angle = 45))+geom_vline(xintercept = 2016, color="red")
plot2
plot2

ggsave("./results/emp2.png", height = 4, width = 8)

m1<-feglm(nonemp~lag_ltc*after+ age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1)

#  check parallel trends 
m1a<-feglm(nonemp~lag_ltc*year+ age_dv+sex_dv+nchild_dv+degree, family=binomial(), data = data[after==0], weights =data[after==0]$lwt
, panel.id = "pidp")
summary(m1a)
res_m1a <- broom::tidy(m1a) %>%
  mutate(
    estimate = round(estimate, 2),
    std.error = round(std.error, 2),
    statistic = round(statistic, 2),
    p.value = round(p.value, 2)
  )
fwrite(res_m1a, "./results/nonemp1.csv")

# derive DiD
did <- avg_comparisons(
  m1,
  newdata = "mean", 
  variables = "lag_ltc",
  by = c("after"),
  comparison = "difference", 
  hypothesis = "b2-b1=0"
)
did

res4<-as.data.table(did)
res4[, res:="LTC exiting employment"]


#  combine tresults 
results<-as.data.table(rbind(res1, res2, res3, res4))

fwrite(results, "./results/table1.csv")

#  estimate absolute numbers
#  exiting employment
data<-indresphh[lag_emp==1 ]

# % exiting employment
m1b<-feglm(nonemp~lag_ltc*after, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1b)
#  % exiting
marg <- avg_predictions(
  m1b,
  newdata = "mean", 
  variables = c("lag_ltc","after")
)
marg

exit<-marg$estimate[4]

#  % with in employment with ltc 
#  exiting employment
data<-indresphh[lag_emp==1]

m1b<-feglm(lag_ltc~after, family=binomial(), data = data, weights =data$lwt, panel.id = "pidp")
summary(m1b)

marg <- avg_predictions(
  m1b,
  newdata = "mean", 
  variables = c("after")
)
marg

ltc<-marg$estimate[2]

#  from ons number in employment 16-64
numemp<-33860000

#  number new poverty
numemp
ltc
exit
res1$estimate
numemp*ltc*exit*res1$estimate

numemp*ltc*exit*res2$estimate
