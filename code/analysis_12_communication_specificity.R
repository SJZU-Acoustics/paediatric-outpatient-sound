source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
a<-new_analysis('analysis_12_communication_specificity');set.seed(231012)
h<-droplevels(byrole$HCW);ys<-c('communication_specific','task_interference_specific');out<-list();ext<-list()
for(y in ys){
 out[[length(out)+1]]<-slope(h,y,'PNL_common',control('HCW'))
 fit<-lm(reformulate(c(families,control('HCW')),y),h)
 out[[length(out)+1]]<-robust(fit)%>%filter(term%in%families)%>%mutate(outcome=y,predictor=term)
 ext[[length(ext)+1]]<-slope(h,y,'PNL_common',c(control('HCW'),families,nsen_terms))
}
out<-bind_rows(out)%>%fdr();save_table(out,a,'response_specificity_slopes');save_table(bind_rows(ext),a,'specificity_fully_adjusted')
# Bootstrap the prespecified PNL/communication contrast directly at respondent level.
fit<-lm(reformulate(c('PNL_common',control('HCW')),'communication_specific'),h);X<-model.matrix(fit);y<-h$communication_specific
b<-replicate(1000,{ii<-stratified_indices(h);unname(lm.fit(X[ii,,drop=FALSE],y[ii])$coefficients['PNL_common'])})
save_table(data.frame(draw=1:1000,slope=b),a,'communication_contrast_bootstrap')
ci<-quantile(b,c(.025,.975));save_table(data.frame(estimate=coef(fit)['PNL_common'],low=ci[1],high=ci[2],bootstrap_n=1000),a,'communication_contrast_interval')
desc<-h%>%group_by(hospital)%>%summarise(n=n(),communication=mean(NAR_communication),other_impacts=mean(rowMeans(across(all_of(setdiff(impact_cols,'NAR_communication'))))),specificity=mean(communication_specific),.groups='drop');save_table(desc,a,'specificity_descriptives')
