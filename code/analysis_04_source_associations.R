source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages(library(patchwork))
a<-new_analysis('analysis_04_source_associations')
single<-list();joint<-list();sens<-list();r2<-list()
for(g in names(byrole))for(y in c('PNL_common','SEA')){
 z<-droplevels(byrole[[g]]);ctrl<-control(g)
 for(x in source_cols){
  single[[length(single)+1]]<-slope(z,y,x,ctrl) %>% mutate(group=g)
  sens[[length(sens)+1]]<-slope(z,y,x,c(ctrl,nsen_terms)) %>% mutate(group=g)
 }
 fit<-lm(reformulate(c(source_cols,ctrl),y),z)
 joint[[length(joint)+1]]<-robust(fit) %>% filter(term%in%source_cols) %>% mutate(group=g,outcome=y,predictor=term)
 base<-lm(reformulate(ctrl,y),z)
 r2[[length(r2)+1]]<-tibble(group=g,outcome=y,n=nrow(z),base_R2=summary(base)$r.squared,source_R2=summary(fit)$r.squared,incremental_R2=source_R2-base_R2)
}
single<-fdr(bind_rows(single));joint<-fdr(bind_rows(joint));sens<-bind_rows(sens)
save_table(single,a,'individual_source_slopes');save_table(joint,a,'joint_source_slopes');save_table(sens,a,'noise_sensitivity_adjustment');save_table(bind_rows(r2),a,'source_block_R2')
