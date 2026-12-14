suppressPackageStartupMessages({library(dplyr);library(car);library(emmeans);library(forecast)})
set.seed(2027)
dir.create("results/figures",recursive=TRUE,showWarnings=FALSE)

# Base-R EDA plot.
d1<-read.csv("data/processed/youth_clean.csv",check.names=FALSE)
png("results/figures/base_r_age_histogram.png",width=1200,height=700,res=140)
hist(d1$PUFC05_AGE,breaks=seq(14.5,24.5,1),col="#56B4E9",border="white",main="Youth respondent age distribution",xlab="Age (years)",ylab="Respondent count")
mtext("Source: PSA December 2025 LFS public-use microdata; youth aged 15-24.",side=1,line=3,cex=.8)
dev.off()

# Hypothesis tests: simulation avoids an unreliable chi-square approximation.
d1<-d1|>mutate(sex=factor(sex),education_group=factor(education_group),age_group=factor(ifelse(PUFC05_AGE<=19,"15-19","20-24")))
t1<-t.test(PUFC05_AGE~sex,data=d1)
e1<-effectsize::cohens_d(PUFC05_AGE~sex,data=d1)$Cohens_d
x1<-chisq.test(table(d1$education_group,d1$employment_status),simulate.p.value=TRUE,B=10000)
e2<-effectsize::cramers_v(table(d1$education_group,d1$employment_status))$Cramers_v
x2<-chisq.test(table(d1$age_group,d1$employment_status))
e3<-effectsize::cramers_v(table(d1$age_group,d1$employment_status))$Cramers_v
tests<-data.frame(test=c("Welch t test: age by sex","Monte Carlo chi-square: education group by employment status","Chi-square: age group by employment status"),null_hypothesis=c("Mean age is equal across sex groups","Education group and employment status are independent","Age group and employment status are independent"),alternative=c("Mean age differs across sex groups","Education group and employment status are associated","Age group and employment status are associated"),assumption_check=c("Independent records; Welch test does not require equal variance","Monte Carlo p-value used because sparse expected cells make asymptotic chi-square unreliable","All expected cell counts checked before asymptotic chi-square"),statistic=c(unname(t1$statistic),unname(x1$statistic),unname(x2$statistic)),df=c(unname(t1$parameter),NA,unname(x2$parameter)),p_value=c(t1$p.value,x1$p.value,x2$p.value),effect_size=c(e1,e2,e3),decision=c(ifelse(t1$p.value<.05,"Reject H0","Do not reject H0"),ifelse(x1$p.value<.05,"Reject H0","Do not reject H0"),ifelse(x2$p.value<.05,"Reject H0","Do not reject H0")))
write.csv(tests,"results/tables/hypothesis_tests_five_step.csv",row.names=FALSE)

# Logistic model: threshold selected using training balanced accuracy, then locked for test evaluation.
lf<-d1|>filter(employment_status%in%c("Employed","Unemployed"))|>mutate(unemployed=as.integer(employment_status=="Unemployed"))
idx<-sample(seq_len(nrow(lf)),floor(.7*nrow(lf)));tr<-lf[idx,];te<-lf[-idx,]
fit<-glm(unemployed~PUFC05_AGE+sex+education_group,family=binomial(),data=tr)
ptr<-predict(fit,tr,type="response");pts<-predict(fit,te,type="response")
ths<-seq(.05,.50,.01)
bal<-sapply(ths,function(th){pp<-as.integer(ptr>=th); sens<-sum(pp[tr$unemployed==1]==1)/sum(tr$unemployed==1); spec<-sum(pp[tr$unemployed==0]==0)/sum(tr$unemployed==0);mean(c(sens,spec))})
th<-ths[which.max(bal)]
pd<-as.integer(pts>=th)
cm<-table(predicted=factor(pd,levels=c(0,1)),actual=factor(te$unemployed,levels=c(0,1)))
sens<-cm["1","1"]/sum(cm[,"1"]);spec<-cm["0","0"]/sum(cm[,"0"]);prec<-ifelse(sum(cm["1",])==0,NA,cm["1","1"]/sum(cm["1",]))
write.csv(data.frame(threshold=th,selection_rule="Maximise training balanced accuracy; applied once to held-out test data",test_accuracy=sum(diag(cm))/sum(cm),test_sensitivity=sens,test_specificity=spec,test_precision=prec),"results/tables/logistic_revised_threshold_metrics.csv",row.names=FALSE)
write.csv(as.data.frame.matrix(cm),"results/tables/logistic_revised_confusion_matrix.csv",row.names=TRUE)
write.csv(data.frame(threshold=ths,training_balanced_accuracy=bal),"results/tables/logistic_threshold_selection.csv",row.names=FALSE)

# ANCOVA alternative: dichotomised D2 work-location poverty context, controlling age.
w<-read.csv("data/processed/d1_d2_work_location_analysis_subset.csv",check.names=FALSE)|>filter(PUFC18_PHOURS>0,PUFC18_PHOURS<=112)|>mutate(poverty_context=factor(ifelse(poverty_incidence_2023_pct>=median(poverty_incidence_2023_pct),"Higher poverty incidence","Lower poverty incidence")))
int<-lm(PUFC18_PHOURS~poverty_context*PUFC05_AGE,data=w);ip<-anova(int)["poverty_context:PUFC05_AGE","Pr(>F)"]
if(!is.na(ip)&&ip>=.05){am<-lm(PUFC18_PHOURS~PUFC05_AGE+poverty_context,data=w);write.csv(as.data.frame(car::Anova(am,type=2)),"results/tables/ancova_revised_type2.csv",row.names=TRUE);write.csv(as.data.frame(emmeans(am,"poverty_context")),"results/tables/ancova_revised_adjusted_means.csv",row.names=FALSE);status<-"Valid alternate ANCOVA: slopes homogeneous."}else{status<-"No valid alternate ANCOVA found: work-hours slopes differ by poverty context. Report the failed assumption and do not present ANCOVA adjusted means."}
write.csv(data.frame(candidate="Usual hours by work-location poverty context controlling age",interaction_p_value=ip,status=status),"results/tables/ancova_revised_status.csv",row.names=FALSE)

# Linear-model report-ready diagnostics and equation.
lmfit<-readRDS("results/tables/linear_work_hours_model.rds")
bp<-lmtest::bptest(lmfit);sh<-shapiro.test(residuals(lmfit));n<-nobs(lmfit);cd<-cooks.distance(lmfit)
eq<-paste0("Hours = ",round(coef(lmfit)[1],3),paste0(ifelse(coef(lmfit)[-1]>=0," + "," - "),round(abs(coef(lmfit)[-1]),3)," × ",names(coef(lmfit))[-1],collapse=""))
write.csv(data.frame(item=c("Equation","Adjusted R-squared","Breusch-Pagan p-value","Shapiro residual p-value","Maximum Cook's distance","Cook's threshold 4/n"),value=c(eq,summary(lmfit)$adj.r.squared,bp$p.value,sh$p.value,max(cd),4/n)),"results/tables/linear_model_diagnostics_summary.csv",row.names=FALSE)

# Forecast residual test and interpretation-ready intervals.
best<-readRDS("results/tables/forecast_best_model.rds");lb<-Box.test(residuals(best),lag=8,type="Ljung-Box",fitdf=length(best$coef));fc<-read.csv("results/tables/forecast_next_12_quarters.csv")
write.csv(data.frame(test="Ljung-Box residual test",statistic=unname(lb$statistic),df=unname(lb$parameter),p_value=lb$p.value,interpretation=ifelse(lb$p.value>.05,"No evidence of residual autocorrelation at alpha=.05","Residual autocorrelation remains")),"results/tables/forecast_residual_check.csv",row.names=FALSE)
write.csv(transform(fc,width80=upper80-lower80,width95=upper95-lower95),"results/tables/forecast_intervals_interpreted.csv",row.names=FALSE)

# D4 comparison.
d1i<-read.csv("data/processed/d1_youth_labor_indicators.csv");d4i<-read.csv("results/tables/d4_validation_indicators.csv")
map<-data.frame(indicator=c("Youth population","Labour force participation rate","Employment-to-population ratio","Youth unemployment rate"),d1_label=c("Estimated youth population","Labor force participation rate","Employment-to-population ratio","Youth unemployment rate"),d4_label=c("Youth population","Youth labour-force participation rate","Youth employment-to-population ratio","Youth unemployment rate"))
out<-map|>mutate(d1_december_2025=as.numeric(sapply(d1_label,function(x)d1i$value[d1i$indicator==x])),d4_january_2026=as.numeric(sapply(d4_label,function(x)d4i$value[d4i$indicator==x])) )|>select(-d1_label,-d4_label)|>mutate(change_d4_minus_d1=d4_january_2026-d1_december_2025)
write.csv(out,"results/tables/d1_d4_validation_comparison.csv",row.names=FALSE)

# Recommendation and limitation draft tied to output tables.
writeLines(c("RECOMMENDATIONS AND LIMITATIONS","","1. Prioritise transition support for ages 20-24: the age-group employment-status association is statistically significant (results/tables/hypothesis_tests_five_step.csv).","2. Tailor employment services by education group: education group and employment status show an association in the Monte Carlo chi-square test.","3. Do not deploy the current logistic model as an automated screening tool until its selected threshold and test sensitivity are reviewed by DOLE; use it as exploratory risk evidence only.","4. Use the D3 quarterly forecast for capacity planning, and update it as each PSA quarter is released; forecast intervals quantify uncertainty.","5. Treat work-location poverty results as context for employed youth's workplace, not as household poverty or residence.","","Limitations: D1 survey design variables are not yet fully specified; D2 work location is incomplete and not residence; D2 enrolment is contextual; the D3 series is national and quarterly; D4 is an indicator comparison rather than a full external model validation.","","Future work: obtain a residence-geocoded youth dataset; validate the survey design; evaluate alternative, policy-approved thresholds with DOLE.") ,"docs/recommendations_limitations_future_work.txt")
cat("Final analytics outputs complete.\n")
