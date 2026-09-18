source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({library(lmerTest);library(emmeans);library(patchwork)})
emm_options(lmer.df='satterthwaite')
a<-new_analysis('analysis_14_source_space_mapping')
family_labels<-c(SA_human='Human voices',SA_media='Media playback',SA_operations='Operational sounds',SA_outdoor='Outdoor environment')
primary<-list();joint<-list();simple<-list();secondary<-list();simple_single<-list();omnibus<-list()
for(g in names(byrole)){
 z<-droplevels(byrole[[g]]);ct<-control(g);zl<-zone_long(z)
 full<-lmer(as.formula(paste0('PNL~zone_rating*(',paste(families,collapse='+'),')+zone_rating*hospital+',paste(ct,collapse='+'),'+(1|resp_id)')),zl,REML=TRUE)
 an<-as.data.frame(anova(full,type=2))%>%rownames_to_column('term');omnibus[[length(omnibus)+1]]<-an%>%mutate(group=g)
 for(fm in families){r<-an[an$term==paste0('zone_rating:',fm),];primary[[length(primary)+1]]<-tibble(group=g,family=fm,label=family_labels[[fm]],F=r$`F value`,NumDF=r$NumDF,DenDF=r$DenDF,p=r$`Pr(>F)`)}
 reduced<-lmer(as.formula(paste0('PNL~zone_rating+',paste(families,collapse='+'),'+zone_rating*hospital+',paste(ct,collapse='+'),'+(1|resp_id)')),zl,REML=TRUE)
 lrt<-anova(reduced,full,refit=TRUE)
 joint[[length(joint)+1]]<-tibble(group=g,n_respondents=nrow(z),n_ratings=nrow(zl),chisq=lrt$Chisq[2],df=lrt$Df[2],p=lrt$`Pr(>Chisq)`[2])
 for(fm in families){
  tr<-as.data.frame(emtrends(full,~zone_rating,var=fm))
  simple[[length(simple)+1]]<-tibble(group=g,family=fm,label=family_labels[[fm]],zone=as.character(tr$zone_rating),estimate=tr[[paste0(fm,'.trend')]],SE=tr$SE,low=tr$lower.CL,high=tr$upper.CL)
 }
 for(i in 1:10){
  x<-source_cols[i]
  fs<-lmer(as.formula(paste0('PNL~zone_rating*',x,'+zone_rating*hospital+',paste(ct,collapse='+'),'+(1|resp_id)')),zl,REML=TRUE)
  ans<-as.data.frame(anova(fs,type=2))%>%rownames_to_column('term');r<-ans[ans$term==paste0('zone_rating:',x),]
  secondary[[length(secondary)+1]]<-tibble(group=g,source=source_labels[i],predictor=x,F=r$`F value`,NumDF=r$NumDF,DenDF=r$DenDF,p=r$`Pr(>F)`)
  tr<-as.data.frame(emtrends(fs,~zone_rating,var=x))
  simple_single[[length(simple_single)+1]]<-tibble(group=g,source=source_labels[i],predictor=x,zone=as.character(tr$zone_rating),estimate=tr[[paste0(x,'.trend')]],SE=tr$SE,low=tr$lower.CL,high=tr$upper.CL)
 }
}
primary<-bind_rows(primary)%>%fdr();secondary<-bind_rows(secondary)%>%fdr();joint<-bind_rows(joint)%>%mutate(p_holm=p.adjust(p,'holm'))
simple<-bind_rows(simple);simple_single<-bind_rows(simple_single)
save_table(primary,a,'family_zone_interactions');save_table(secondary,a,'source_zone_interactions');save_table(joint,a,'joint_interaction_tests');save_table(simple,a,'family_zone_slopes');save_table(simple_single,a,'source_zone_slopes');save_table(bind_rows(omnibus),a,'primary_model_anova')
