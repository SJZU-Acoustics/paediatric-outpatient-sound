suppressPackageStartupMessages({library(tidyverse);library(sandwich);library(lmtest);library(jsonlite);library(ggplot2)})
project<-normalizePath(Sys.getenv('P23_RELEASE'))
core<-file.path(Sys.getenv('P23_WORKDIR'),'data')
explore<-file.path(Sys.getenv('P23_WORKDIR'),'analysis')
dat<-read.csv(file.path(core,'respondents_analysis.csv'),check.names=FALSE) %>%
 mutate(group=factor(group,levels=c('Caregiver','HCW')),hospital=factor(hospital),
        wave=factor(questionnaire_version,levels=c('source','dachuang'),labels=c('Source','Later')),
        gender=factor(gender),occupation=factor(occupation),sensitivity=NSen_sensitivity_0_100/10,
        return_visit=as.integer(visit_frequency>1),NSen_items_complete=tolower(NSen_items_complete)=='true')
dat<-dat %>% group_by(group,hospital) %>% mutate(stratum_n=n()) %>% ungroup()
large<-dat %>% filter(stratum_n>=10) %>% droplevels()
byrole<-split(large,large$group)
counts<-table(dat$hospital,dat$group)
overlap<-dat %>% filter(hospital %in% rownames(counts)[apply(counts>0,1,all)]) %>% droplevels()
matched<-dat %>% filter(hospital %in% rownames(counts)[apply(counts>=10,1,all)]) %>% droplevels()
acoustic<-read.csv(file.path(core,'acoustic_recordings_analysis.csv'),check.names=FALSE)
source_cols<-paste0('SA_',1:10,'_harmonised');salience_cols<-paste0('SS_',1:10);product_cols<-paste0('NA_',1:10,'_harmonised')
source_labels<-c('Children crying','Child/caregiver talk','Staff–caregiver talk','Television cartoons','Phone/tablet playback','Footsteps/trolleys','Electronic paging','Medical equipment','HVAC/disinfection','Outdoor environment')
zone_cols<-paste0('PNL_',c('waiting','consult','infusion'),'_harmonised')
impact_cols<-paste0('NAR_',c('communication','attention','stress','fatigue','vocal','headache'))
families<-c('SA_human','SA_media','SA_operations','SA_outdoor')
# Derived contrasts for the new-angle campaign; all remain reproducible here.
add_contrasts<-function(z){
 for(i in 1:10){z[[paste0('relative_SA_',i)]]<-z[[source_cols[i]]]-z$SA_mean}
 ranks<-t(apply(z[source_cols],1,rank,ties.method='average'))
 for(i in 1:10)z[[paste0('rank_SA_',i)]]<-ranks[,i]
 z$communication_specific<-z$NAR_communication-rowMeans(z[setdiff(impact_cols,'NAR_communication')])
 z$task_interference_specific<-rowMeans(z[c('NAR_communication','NAR_attention')])-rowMeans(z[c('NAR_stress','NAR_fatigue','NAR_vocal','NAR_headache')])
 z
}
dat<-add_contrasts(dat);large<-add_contrasts(large);matched<-add_contrasts(matched);overlap<-add_contrasts(overlap);byrole<-split(large,large$group)
control<-function(g)if(g=='HCW')c('hospital','gender','occupation','tenure')else c('hospital','gender','age','length_of_stay','return_visit')
usable_controls<-function(z,cols)cols[vapply(cols,function(v)if(v%in%names(z))length(unique(na.omit(z[[v]])))>1 else TRUE,logical(1))]
nsen_terms<-c('sensitivity','sensitivity:wave')
new_analysis<-function(name){
 a<-file.path(explore,name);dir.create(file.path(a,'outcome'),recursive=TRUE,showWarnings=FALSE);a
}
save_table<-function(x,a,name)write.csv(x,file.path(a,'outcome',paste0(name,'.csv')),row.names=FALSE,na='')
robust<-function(fit,type='HC3'){
 if(type=='HC3' && any(hatvalues(fit)>1-1e-8))type<-'HC1'
 v<-vcovHC(fit,type=type);b<-coef(fit);b<-b[!is.na(b)];se<-sqrt(diag(v));df<-df.residual(fit)
 tibble(term=names(b),estimate=unname(b),se=unname(se),low=unname(b-qt(.975,df)*se),high=unname(b+qt(.975,df)*se),p=unname(2*pt(-abs(b/se),df)),n=nobs(fit),r2=summary(fit)$r.squared,se_type=type)
}
slope<-function(z,y,x,controls=character(),type='HC3'){
 fit<-lm(reformulate(unique(c(x,controls)),y),data=z)
 robust(fit,type) %>% filter(term==x) %>% mutate(outcome=y,predictor=x)
}
fdr<-function(d)d %>% mutate(q=p.adjust(p,'BH'))
stratified_indices<-function(z)unlist(lapply(split(seq_len(nrow(z)),z$hospital,drop=TRUE),function(ids)sample(ids,length(ids),replace=TRUE)),use.names=FALSE)
zone_long<-function(d) d %>% pivot_longer(all_of(zone_cols),names_to='zone_rating',values_to='PNL') %>% mutate(zone_rating=factor(zone_rating,levels=zone_cols,labels=c('Waiting','Consultation','Infusion')))
