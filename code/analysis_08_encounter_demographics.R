source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
a<-new_analysis('analysis_08_encounter_demographics')
out<-list();ns<-list()
for(g in names(byrole))for(y in c('PNL_common','SEA')){
 z<-droplevels(byrole[[g]]);terms<-if(g=='HCW')c('tenure','occupation2')else c('length_of_stay','return_visit','age')
 fit<-lm(reformulate(control(g),y),z)
 out[[length(out)+1]]<-robust(fit) %>% filter(term%in%terms) %>% mutate(group=g,outcome=y)
 fitns<-lm(reformulate(c(control(g),nsen_terms),y),z)
 ns[[length(ns)+1]]<-robust(fitns) %>% filter(term%in%terms) %>% mutate(group=g,outcome=y)
}
out<-bind_rows(out) %>% fdr();save_table(out,a,'encounter_demographic_slopes');save_table(bind_rows(ns),a,'encounter_with_NSen')
