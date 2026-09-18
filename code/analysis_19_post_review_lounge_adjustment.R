# Additional lounge-rating adjustment for mean source annoyance and version-aware noise sensitivity.
# Each adjustment set uses a separate seven-response BH correction.
source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
a<-new_analysis('analysis_19_post_review_lounge_adjustment');set.seed(231019)
h<-droplevels(byrole$HCW);ct<-control('HCW')
sets<-list(primary=c(ct,'PNL_common'),with_SA=c(ct,'PNL_common','SA_mean'),with_NSen=c(ct,'PNL_common',nsen_terms),with_both=c(ct,'PNL_common','SA_mean',nsen_terms))
res<-bind_rows(lapply(names(sets),function(s)bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_lounge_harmonised',sets[[s]])))%>%fdr()%>%mutate(specification=s)))
save_table(res,a,'lounge_slopes_further_adjustment')
# The primary set must reproduce A16's adjusted lounge slopes exactly.
a16<-read.csv(file.path(explore,'analysis_16_staff_occupation_and_lounge/outcome/lounge_response_slopes_adjusted.csv'))
pr<-res%>%filter(specification=='primary')
stopifnot(nrow(pr)==7,max(abs(pr$estimate-a16$estimate[match(pr$outcome,a16$outcome)]))<1e-8,max(abs(pr$q-a16$q[match(pr$outcome,a16$outcome)]))<1e-8)
