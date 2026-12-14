suppressPackageStartupMessages({library(dplyr);library(ggplot2);library(effectsize)})
set.seed(2027)
dir.create("results/figures",recursive=TRUE,showWarnings=FALSE)
d1<-read.csv("data/processed/youth_clean.csv",check.names=FALSE)|>mutate(sex=factor(sex),education_group=factor(education_group),age_group=factor(ifelse(PUFC05_AGE<=19,"15-19","20-24")),unemployed=as.integer(employment_status=="Unemployed"),in_labor_force=as.integer(employment_status%in%c("Employed","Unemployed")))
lf<-filter(d1,in_labor_force==1)
write.csv(d1|>summarise(across(c(PUFC05_AGE,PUFPWGTPRV),list(n=~sum(!is.na(.)),mean=~mean(.,na.rm=TRUE),median=~median(.,na.rm=TRUE),sd=~sd(.,na.rm=TRUE),min=~min(.,na.rm=TRUE),max=~max(.,na.rm=TRUE)))),"results/tables/eda_numeric_summary.csv",row.names=FALSE)
cap<-"Source: PSA December 2025 LFS public-use microdata; youth aged 15-24."
ps<-list(
ggplot(d1,aes(PUFC05_AGE))+geom_histogram(binwidth=1,fill="#0072B2",color="white")+labs(title="Age distribution of youth respondents",x="Age (years)",y="Respondent count",caption=cap)+theme_minimal(),
ggplot(d1,aes(sex,PUFC05_AGE,fill=sex))+geom_boxplot(show.legend=FALSE)+labs(title="Youth age by sex",x="Sex",y="Age (years)",caption=cap)+theme_minimal(),
ggplot(d1,aes(education_group,fill=employment_status))+geom_bar(position="fill")+coord_flip()+scale_y_continuous(labels=scales::percent)+labs(title="Employment status by education group",x="Education group",y="Share",caption=cap)+theme_minimal(),
ggplot(d1,aes(age_group,fill=employment_status))+geom_bar(position="fill")+scale_y_continuous(labels=scales::percent)+labs(title="Employment status by age group",x="Age group",y="Share",caption=cap)+theme_minimal(),
ggplot(lf,aes(PUFC05_AGE,unemployed))+geom_jitter(height=.04,width=.1,alpha=.2)+geom_smooth(method="glm",method.args=list(family="binomial"),color="#D55E00")+labs(title="Unemployment probability by age",x="Age",y="Unemployed",caption=cap)+theme_minimal())
for(i in seq_along(ps))ggsave(sprintf("results/figures/eda_%02d.png",i),ps[[i]],width=8,height=5,dpi=250)
t1<-t.test(PUFC05_AGE~sex,data=d1); c1<-chisq.test(table(d1$education_group,d1$employment_status));c2<-chisq.test(table(d1$age_group,d1$employment_status))
tests<-data.frame(test=c("Welch t test: age by sex","Chi-square: education by status","Chi-square: age group by status"),statistic=c(unname(t1$statistic),unname(c1$statistic),unname(c2$statistic)),df=c(unname(t1$parameter),unname(c1$parameter),unname(c2$parameter)),p_value=c(t1$p.value,c1$p.value,c2$p.value),effect_size=c(cohens_d(PUFC05_AGE~sex,data=d1)$Cohens_d,cramers_v(table(d1$education_group,d1$employment_status))$Cramers_v,cramers_v(table(d1$age_group,d1$employment_status))$Cramers_v))
write.csv(tests,"results/tables/hypothesis_tests.csv",row.names=FALSE)
idx<-sample(seq_len(nrow(lf)),floor(.7*nrow(lf)));tr<-lf[idx,];te<-lf[-idx,]
logit<-glm(unemployed~PUFC05_AGE+sex+education_group,family=binomial(),data=tr);pr<-predict(logit,te,type="response");pd<-as.integer(pr>=.5);cm<-table(predicted=pd,actual=te$unemployed)
write.csv(as.data.frame(exp(cbind(odds_ratio=coef(logit),confint.default(logit)))),"results/tables/logistic_odds_ratios.csv",row.names=FALSE)
write.csv(as.data.frame.matrix(cm),"results/tables/logistic_confusion_matrix.csv",row.names=TRUE)
accuracy <- mean(pd == te$unemployed)
sensitivity <- if (sum(te$unemployed == 1) == 0) NA_real_ else sum(pd[te$unemployed == 1] == 1) / sum(te$unemployed == 1)
specificity <- if (sum(te$unemployed == 0) == 0) NA_real_ else sum(pd[te$unemployed == 0] == 0) / sum(te$unemployed == 0)
precision <- if (sum(pd == 1) == 0) NA_real_ else sum(te$unemployed[pd == 1] == 1) / sum(pd == 1)
write.csv(data.frame(metric=c("accuracy","sensitivity","specificity","precision"),value=c(accuracy,sensitivity,specificity,precision)),"results/tables/logistic_test_metrics.csv",row.names=FALSE)
saveRDS(logit,"results/tables/logistic_model.rds")
cat("Core EDA, tests, and logistic model complete.\n")
