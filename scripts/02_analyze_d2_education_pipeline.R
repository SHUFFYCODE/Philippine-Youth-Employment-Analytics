suppressPackageStartupMessages(library(ggplot2))
d<-read.csv('data/processed/d2_enrollment_long.csv',check.names=FALSE)
n<-subset(d,geography_level=='national'&sex=='Total')
n$school_year<-factor(n$school_year,levels=sort(unique(n$school_year)))
w<-reshape(n[,c('school_year','school_level','net_enrollment_rate')],idvar='school_year',timevar='school_level',direction='wide')
names(w)<-sub('net_enrollment_rate.','',names(w),fixed=TRUE)
w$JHS_SHS_gap<-w$JHS-w$SHS
write.csv(w,'results/tables/d2_national_jhs_shs_comparison.csv',row.names=FALSE)
q<-subset(d,geography_level=='national'&sex%in%c('Male','Female')&school_year=='2022-2023')
z<-reshape(q[,c('school_level','sex','net_enrollment_rate')],idvar='school_level',timevar='sex',direction='wide')
names(z)<-sub('net_enrollment_rate.','',names(z),fixed=TRUE); z$female_minus_male<-z$Female-z$Male
write.csv(z,'results/tables/d2_2022_2023_sex_gap.csv',row.names=FALSE)
p<-ggplot(n,aes(school_year,net_enrollment_rate,group=school_level,color=school_level))+geom_line(linewidth=1.1)+geom_point(size=2.8)+geom_text(aes(label=sprintf('%.1f',net_enrollment_rate)),vjust=-.8,show.legend=FALSE,size=3.2)+scale_color_manual(values=c(JHS='#0072B2',SHS='#D55E00'))+labs(title='Philippine net enrolment rates: JHS and SHS',subtitle='Public and private schools, total enrolment; SY 2018-2019 to 2022-2023',x=NULL,y='Net enrolment rate (%)',color='School level',caption='Source: PSA OpenSTAT / Department of Education, Tables 10.3a and 10.3b.')+coord_cartesian(ylim=c(35,100))+theme_minimal(base_size=12)+theme(legend.position='top',plot.title=element_text(face='bold'))
ggsave('results/figures/figure_4_education_pipeline.png',p,width=9,height=5.5,dpi=300)
latest<-w[w$school_year=='2022-2023',]; initial<-w[w$school_year=='2018-2019',]
lines<-c('D2 EDUCATION-PIPELINE RESULTS','',paste0('National JHS net enrolment: ',sprintf('%.2f',initial$JHS),'% (2018-2019) to ',sprintf('%.2f',latest$JHS),'% (2022-2023).'),paste0('National SHS net enrolment: ',sprintf('%.2f',initial$SHS),'% (2018-2019) to ',sprintf('%.2f',latest$SHS),'% (2022-2023).'),paste0('JHS-SHS gap: ',sprintf('%.2f',initial$JHS_SHS_gap),' to ',sprintf('%.2f',latest$JHS_SHS_gap),' percentage points.'),paste0('In 2022-2023, female-minus-male gaps were ',paste(paste0(z$school_level,': ',sprintf('%.2f',z$female_minus_male),' pp'),collapse='; '),'.'),'', 'Interpretation: D2 establishes the earlier education pipeline only. It is not a causal explanation or a merged regional estimate for the December 2025 LFS outcomes.')
writeLines(lines,'results/tables/d2_education_pipeline_results.txt')
cat('D2 analysis complete: figure_4_education_pipeline.png and three results tables created.\n')
