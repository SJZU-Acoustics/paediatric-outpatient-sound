source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages(library(patchwork))
a<-new_analysis('analysis_17_perception_measurement_concordance');set.seed(231017)
measured<-"Chaoyang Second People's Hospital"
cy<-dat%>%filter(hospital==measured)%>%droplevels()
zone_names<-c('Waiting','Consultation','Infusion')
# Perceived ratings of the three rated spaces at the measured hospital, by role.
perceived<-list()
for(g in levels(cy$group)){
 z<-cy[cy$group==g,];M<-as.matrix(z[zone_cols])
 boot<-replicate(1000,colMeans(M[sample(nrow(M),replace=TRUE),,drop=FALSE]))
 perceived[[length(perceived)+1]]<-tibble(group=g,n=nrow(z),zone=zone_names,mean=colMeans(M),low=apply(boot,1,quantile,.025),high=apply(boot,1,quantile,.975),share_8_or_more=colMeans(M>=8))%>%mutate(perceived_rank=rank(-mean))
}
perceived<-bind_rows(perceived);save_table(perceived,a,'perceived_zone_ratings_measured_hospital')
# Within-person ordering: which rated space each respondent rates highest.
ordering<-cy%>%mutate(top=apply(as.matrix(cy[zone_cols]),1,function(r){m<-which(r==max(r));if(length(m)>1)'Tie' else zone_names[m]}))%>%count(group,top)%>%group_by(group)%>%mutate(share=n/sum(n))%>%ungroup();save_table(ordering,a,'within_person_top_zone')
pairwise<-cy%>%group_by(group)%>%summarise(n=n(),waiting_above_infusion=mean(PNL_waiting_harmonised>PNL_infusion_harmonised),infusion_above_waiting=mean(PNL_infusion_harmonised>PNL_waiting_harmonised),waiting_above_consultation=mean(PNL_waiting_harmonised>PNL_consult_harmonised),infusion_above_consultation=mean(PNL_infusion_harmonised>PNL_consult_harmonised),.groups='drop');save_table(pairwise,a,'within_person_pairwise_ordering')
# Measured descriptors of the rated spaces (zone 3 waiting, 5/6 consultation rooms, 4 infusion).
energy<-function(x)10*log10(mean(10^(x/10)))
zone_measured<-acoustic%>%group_by(zone_no,zone)%>%summarise(recordings=n(),LAeq=energy(LAeq_mean_ears),L95=mean(L95_mean_ears),L5=mean(L5_mean_ears),fluctuation=mean(L5_L95_mean_ears),loudness=mean(N_mean_ears),sharpness=mean(S_mean_ears),.groups='drop')
rated<-bind_rows(zone_measured%>%filter(zone_no%in%c(3,4,5,6))%>%mutate(rated_space=c(`3`='Waiting',`4`='Infusion',`5`='Consultation',`6`='Consultation')[as.character(zone_no)]),
 acoustic%>%filter(zone_no%in%c(5,6))%>%summarise(zone_no=NA_integer_,zone='Both consultation rooms pooled',recordings=n(),LAeq=energy(LAeq_mean_ears),L95=mean(L95_mean_ears),L5=mean(L5_mean_ears),fluctuation=mean(L5_L95_mean_ears),loudness=mean(N_mean_ears),sharpness=mean(S_mean_ears))%>%mutate(rated_space='Consultation'))
save_table(rated,a,'measured_descriptors_rated_spaces')
concord<-rated%>%filter(zone_no%in%c(3,4)|zone=='Both consultation rooms pooled')%>%mutate(level_rank=rank(-LAeq),background_rank=rank(-L95),fluctuation_rank=rank(-fluctuation))%>%select(rated_space,LAeq,L95,fluctuation,level_rank,background_rank,fluctuation_rank)
concord<-perceived%>%select(group,zone,mean,perceived_rank)%>%pivot_wider(names_from=group,values_from=c(mean,perceived_rank))%>%rename(rated_space=zone)%>%left_join(concord,by='rated_space');save_table(concord,a,'perceived_versus_measured_ranks')
# Threshold exceedance across the eleven zones (recording counts of eight).
exceed<-acoustic%>%group_by(zone_no,zone)%>%summarise(recordings=n(),LAeq_above_60=sum(LAeq_mean_ears>60),LAeq_above_65=sum(LAeq_mean_ears>65),LAeq_above_70=sum(LAeq_mean_ears>70),LAeq_above_75=sum(LAeq_mean_ears>75),L95_above_55=sum(L95_mean_ears>55),L95_above_60=sum(L95_mean_ears>60),L95_above_65=sum(L95_mean_ears>65),LAeq_min=min(LAeq_mean_ears),LAeq_max=max(LAeq_mean_ears),.groups='drop');save_table(exceed,a,'threshold_exceedance_by_zone')
# Share rating each zone at 8 or above, matched sample and all respondents.
high<-bind_rows(matched%>%mutate(sample='matched_182'),dat%>%mutate(sample='all_219'))%>%group_by(sample,group)%>%summarise(n=n(),across(all_of(zone_cols),~mean(.x>=8)),.groups='drop')%>%rename_with(~zone_names,all_of(zone_cols));save_table(high,a,'share_rating_8_or_more')
