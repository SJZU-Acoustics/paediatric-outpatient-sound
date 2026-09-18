source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({library(lmerTest);library(emmeans);library(patchwork)})
emm_options(lmer.df='satterthwaite')
a<-new_analysis('analysis_16_staff_occupation_and_lounge');set.seed(231016)
h<-droplevels(byrole$HCW);ct<-control('HCW');ct_no_occ<-setdiff(ct,'occupation')
# (a) Occupation by zone over the four staff-rated spaces, lounge included.
four<-c(zone_cols,'PNL_lounge_harmonised');zone_names<-c('Waiting','Consultation','Infusion','Lounge')
zl<-h%>%pivot_longer(all_of(four),names_to='zone_rating',values_to='PNL')%>%mutate(zone_rating=factor(zone_rating,levels=four,labels=zone_names))
fit<-lmer(PNL~occupation*zone_rating+hospital*zone_rating+gender+tenure+(1|resp_id),zl,REML=TRUE)
om<-as.data.frame(anova(fit,type=2))%>%rownames_to_column('term');save_table(om,a,'occupation_zone_omnibus')
em<-emmeans(fit,~occupation|zone_rating,weights='proportional');est<-as.data.frame(em)%>%mutate(occupation=factor(occupation,levels=c('1','2'),labels=c('Physician','Nurse')));save_table(est,a,'occupation_zone_estimates')
occ<-as.data.frame(contrast(em,'revpairwise'))%>%mutate(p_holm=p.adjust(p.value,'holm'));save_table(occ,a,'occupation_zone_contrasts')
zone_within<-as.data.frame(pairs(emmeans(fit,~zone_rating|occupation,weights='proportional'),adjust='holm'));save_table(zone_within,a,'zone_pairs_within_occupation')
# (b) Relative source priorities by occupation, with a whole-profile permutation.
cols<-paste0('relative_SA_',1:10)
rel<-bind_rows(lapply(1:10,function(i)robust(lm(reformulate(c('occupation','hospital','gender','tenure'),cols[i]),h))%>%filter(term=='occupation2')%>%mutate(source=source_labels[i],feature=cols[i])))%>%fdr();save_table(rel,a,'relative_source_occupation_contrasts')
X0<-model.matrix(~hospital+gender+tenure,h);X<-model.matrix(~hospital+gender+tenure+occupation,h);Y<-as.matrix(h[cols])
pseudoF<-function(XX){s0<-sum(lm.fit(X0,Y)$residuals^2);s1<-sum(lm.fit(XX,Y)$residuals^2);((s0-s1)/(ncol(XX)-ncol(X0)))/(s1/(nrow(Y)-ncol(XX)))}
obs<-pseudoF(X);blocks<-split(seq_len(nrow(h)),interaction(h$hospital,h$gender,drop=TRUE))
vals<-replicate(1000,{ii<-seq_len(nrow(h));for(ids in blocks)ii[ids]<-sample(ids,length(ids));xp<-X;xp[,'occupation2']<-X[ii,'occupation2'];pseudoF(xp)})
prof<-tibble(n=nrow(h),physicians=sum(h$occupation=='1'),nurses=sum(h$occupation=='2'),pseudo_F=obs,p_permutation=(1+sum(vals>=obs))/1001,occupation_partial_R2=(sum(lm.fit(X0,Y)$residuals^2)-sum(lm.fit(X,Y)$residuals^2))/sum(lm.fit(X0,Y)$residuals^2));save_table(prof,a,'occupation_profile_permutation')
# (c) Responses at equal perceived noise.
resp<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)robust(lm(reformulate(c('occupation','PNL_common','hospital','gender','tenure'),y),h))%>%filter(term=='occupation2')%>%mutate(outcome=y)))%>%fdr();save_table(resp,a,'occupation_response_contrasts')
# (d) The staff lounge.
h$lounge_minus_common<-h$PNL_lounge_harmonised-h$PNL_common
desc<-h%>%group_by(hospital)%>%summarise(n=n(),lounge_mean=mean(PNL_lounge_harmonised),common_mean=mean(PNL_common),share_lounge_below_common=mean(PNL_lounge_harmonised<PNL_common),share_lounge_at_most_3=mean(PNL_lounge_harmonised<=3),.groups='drop')
overall<-h%>%summarise(hospital='All sizeable strata',n=n(),lounge_mean=mean(PNL_lounge_harmonised),common_mean=mean(PNL_common),share_lounge_below_common=mean(PNL_lounge_harmonised<PNL_common),share_lounge_at_most_3=mean(PNL_lounge_harmonised<=3))
gap<-replicate(1000,{ii<-stratified_indices(h);mean(h$lounge_minus_common[ii])})
desc<-bind_rows(desc,overall)%>%mutate(gap_mean=ifelse(hospital=='All sizeable strata',mean(h$lounge_minus_common),NA),gap_low=ifelse(hospital=='All sizeable strata',quantile(gap,.025),NA),gap_high=ifelse(hospital=='All sizeable strata',quantile(gap,.975),NA));save_table(desc,a,'lounge_descriptives')
lounge_adj<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_lounge_harmonised',c(ct,'PNL_common'))))%>%fdr();save_table(lounge_adj,a,'lounge_response_slopes_adjusted')
lounge_raw<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_lounge_harmonised',ct)));save_table(lounge_raw,a,'lounge_response_slopes_unadjusted')
common_given_lounge<-bind_rows(lapply(c(impact_cols,'SEA'),function(y)slope(h,y,'PNL_common',c(ct,'PNL_lounge_harmonised'))));save_table(common_given_lounge,a,'common_response_slopes_given_lounge')
# Figure: occupation by zone (a) and lounge slopes adjusted for clinical-zone noise (b).
