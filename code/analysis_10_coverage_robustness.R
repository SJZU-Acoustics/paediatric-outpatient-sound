source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({library(psych);library(lmerTest);library(emmeans)})
a<-new_analysis('analysis_10_coverage_robustness');set.seed(230922)
# An alternative estimator for the complete seven-outcome staff family.
h<-droplevels(byrole$HCW);ord<-list();extended<-list();sparse<-list();sparse_ns<-list()
for(y in c(impact_cols,'SEA')){
 z<-h;z$ordered_y<-ordered(z[[y]])
 fit<-MASS::polr(reformulate(c('PNL_common',control('HCW')),'ordered_y'),z,Hess=TRUE)
 b<-coef(fit)['PNL_common'];se<-sqrt(diag(vcov(fit)))['PNL_common']
 ord[[length(ord)+1]]<-tibble(outcome=y,log_OR=unname(b),OR=unname(exp(b)),low=unname(exp(b-1.96*se)),high=unname(exp(b+1.96*se)),p=unname(2*pnorm(-abs(b/se))))
 extended[[length(extended)+1]]<-slope(h,y,'PNL_common',c(control('HCW'),'SA_mean',nsen_terms))
 zall<-droplevels(dat[dat$group=='HCW',]);sparse[[length(sparse)+1]]<-slope(zall,y,'PNL_common',control('HCW'))
 sparse_ns[[length(sparse_ns)+1]]<-slope(zall,y,'PNL_common',c(control('HCW'),nsen_terms))
}
ord<-bind_rows(ord)%>%fdr();extended<-bind_rows(extended)%>%fdr();save_table(ord,a,'ordinal_staff_impacts');save_table(extended,a,'staff_with_annoyance_and_NSen');save_table(bind_rows(sparse),a,'all_91_staff_impacts')
save_table(bind_rows(sparse_ns),a,'all_91_staff_with_NSen')
# Three-way zone control: hospital-specific role-by-zone contrasts.
zl<-zone_long(matched)
full<-lmer(PNL~group*zone_rating*hospital+gender+(1|resp_id),zl,REML=TRUE)
om<-as.data.frame(anova(full,type=2))%>%rownames_to_column('term');save_table(om,a,'hospital_role_zone_omnibus')
emm<-emmeans(full,~group|zone_rating+hospital)
rp<-as.data.frame(contrast(emm,'revpairwise')) %>% mutate(p_holm=p.adjust(p.value,'holm'));save_table(rp,a,'hospital_role_zone_contrasts')
# Encounter coding and the incremental repeat-visit association.
c<-droplevels(byrole$Caregiver)
specs<-list(primary=control('Caregiver'),categorical=c('hospital','gender','factor(age)','factor(length_of_stay)','return_visit'),with_PNL=c(control('Caregiver'),'PNL_common'),with_sources_and_PNL=c(control('Caregiver'),'PNL_common','SA_mean'),with_NSen=c(control('Caregiver'),nsen_terms))
enc<-bind_rows(lapply(names(specs),function(sp)bind_rows(lapply(c('PNL_common','SEA'),function(y){ct<-setdiff(specs[[sp]],y);slope(c,y,'return_visit',setdiff(ct,'return_visit'))%>%mutate(specification=sp)}))))
save_table(enc,a,'repeat_visit_specifications')
hetero<-list()
for(y in c('PNL_common','SEA'))hetero[[length(hetero)+1]]<-robust(lm(reformulate(c(control('Caregiver'),'return_visit:wave'),y),c))%>%filter(grepl('return_visit',term))%>%mutate(outcome=y)
save_table(bind_rows(hetero),a,'repeat_visit_wave_interaction')
# Reliability on both questionnaire roles and the available sensitivity item subset.
rel<-list()
for(g in names(byrole)){
 z<-byrole[[g]];blocks<-list(SA_ten=source_cols,PNL_three=zone_cols)
 if(g=='HCW')blocks<-c(blocks,list(SS_ten=salience_cols,Impacts_six=impact_cols))
 for(nm in names(blocks)){
  xx<-z[blocks[[nm]]];alpha<-psych::alpha(xx,check.keys=FALSE,warnings=FALSE)$total$raw_alpha
  ev<-eigen(cor(xx))$values
  rel[[length(rel)+1]]<-tibble(group=g,block=nm,n=nrow(z),items=ncol(xx),alpha=alpha,first_PC_fraction=ev[1]/sum(ev),components_eigenvalue_gt1=sum(ev>1))
 }
}
v<-dat[dat$NSen_items_complete,paste0('NSen_',1:5,'_raw')];v$NSen_2_raw<-8-v$NSen_2_raw
rel[[length(rel)+1]]<-tibble(group='HCW verified subset',block='NSen_five',n=nrow(v),items=5,alpha=psych::alpha(v,check.keys=FALSE,warnings=FALSE)$total$raw_alpha,first_PC_fraction=eigen(cor(v))$values[1]/5,components_eigenvalue_gt1=sum(eigen(cor(v))$values>1))
save_table(bind_rows(rel),a,'reliability_feature_coverage')
# Level/dynamics structure with lounge excluded, and independent ear summaries.
metrics<-c('LAeq','N','S','R','F','L95')
zone<-acoustic%>%group_by(zone_no,zone)%>%summarise(across(all_of(c(paste0(metrics,'_mean_ears'),'L5_L95_mean_ears')),mean),.groups='drop')
features<-c(paste0(metrics,'_mean_ears'),'L5_L95_mean_ears');pca<-list()
for(sp in c('all_zones_seven','without_lounge_seven','all_zones_five')){
 zz<-if(sp=='without_lounge_seven')filter(zone,zone_no!=11)else zone
 ff<-if(sp=='all_zones_five')paste0(c('LAeq','N','S','R','F'),'_mean_ears')else features
 pc<-prcomp(zz[ff],scale.=TRUE)
 pca[[length(pca)+1]]<-tibble(specification=sp,PC1_fraction=pc$sdev[1]^2/sum(pc$sdev^2),PC2_fraction=pc$sdev[2]^2/sum(pc$sdev^2))
 save_table(data.frame(feature=ff,pc$rotation),a,paste0('loadings_',sp))
}
save_table(bind_rows(pca),a,'PCA_coverage')
earrank<-acoustic%>%group_by(zone_no,zone)%>%summarise(L=10*log10(mean(10^(LAeq_L/10))),R=10*log10(mean(10^(LAeq_R/10))),.groups='drop')
save_table(earrank,a,'ear_zone_level_ranking')
