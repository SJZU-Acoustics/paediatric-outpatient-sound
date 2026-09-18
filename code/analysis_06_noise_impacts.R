source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
a<-new_analysis('analysis_06_noise_impacts')
h<-droplevels(byrole$HCW)
primary<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_common',control('HCW')))) %>% fdr()
adjusted<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_common',c(control('HCW'),'SA_mean'))))
ns<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_common',c(control('HCW'),nsen_terms))))
comfort<-list()
for(g in names(byrole))for(w in c('Source','Later')){
 z<-droplevels(byrole[[g]][byrole[[g]]$wave==w,]);ct<-usable_controls(z,control(g))
 comfort[[length(comfort)+1]]<-slope(z,'AC','PNL_common',ct) %>% mutate(group=g,wave=w)
}
comfort<-bind_rows(comfort) %>% fdr()
save_table(primary,a,'PNL_impact_slopes');save_table(adjusted,a,'PNL_with_source_annoyance');save_table(ns,a,'PNL_with_NSen');save_table(comfort,a,'comfort_by_wave')
desc<-h %>% summarise(across(all_of(c(impact_cols,'SEA')),list(mean=mean,sd=sd)));save_table(desc,a,'impact_descriptives')
