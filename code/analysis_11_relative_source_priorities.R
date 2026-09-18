source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({library(glmnet);library(patchwork)})
a<-new_analysis('analysis_11_relative_source_priorities');set.seed(231011)
z<-matched;cols<-paste0('relative_SA_',1:10);rankcols<-paste0('rank_SA_',1:10)
role_effect<-function(ys)bind_rows(lapply(ys,function(y)robust(lm(reformulate(c('group','hospital','gender'),y),z))%>%filter(term=='groupHCW')%>%mutate(source=source_labels[match(y,ys)],feature=y)))%>%fdr()
relative<-role_effect(cols);ranked<-role_effect(rankcols)
save_table(relative,a,'relative_source_role_contrasts');save_table(ranked,a,'rank_source_role_contrasts')
X0<-model.matrix(~hospital+gender,z);X<-model.matrix(~hospital+gender+group,z)
pseudoF<-function(Y,XX){s0<-sum(lm.fit(X0,Y)$residuals^2);s1<-sum(lm.fit(XX,Y)$residuals^2);((s0-s1)/(ncol(XX)-ncol(X0)))/(s1/(nrow(Y)-ncol(XX)))}
blocks<-interaction(z$hospital,z$gender,drop=TRUE);index_blocks<-split(seq_len(nrow(z)),blocks)
perm<-replicate(1000,{ii<-seq_len(nrow(z));for(ids in index_blocks)ii[ids]<-sample(ids,length(ids));ii})
omnibus<-list();permout<-list()
for(kind in c('centred','rank')){
 Y<-as.matrix(z[if(kind=='centred')cols else rankcols]);obs<-pseudoF(Y,X)
 vals<-apply(perm,2,function(ii){xp<-X;xp[,'groupHCW']<-X[ii,'groupHCW'];pseudoF(Y,xp)})
 omnibus[[length(omnibus)+1]]<-tibble(feature=kind,n=nrow(z),pseudo_F=obs,p_permutation=(1+sum(vals>=obs))/1001,role_partial_R2=(sum(lm.fit(X0,Y)$residuals^2)-sum(lm.fit(X,Y)$residuals^2))/sum(lm.fit(X0,Y)$residuals^2))
 permout[[length(permout)+1]]<-tibble(feature=kind,draw=1:1000,pseudo_F=vals)
}
save_table(bind_rows(omnibus),a,'whole_profile_permutation');save_table(bind_rows(permout),a,'profile_permutation_draws')
# The classifier is an additional multivariate readout, always evaluated out of fold.
makefold<-function(strata,k=5){f<-integer(length(strata));for(ids in split(seq_along(strata),strata,drop=TRUE))f[ids]<-sample(rep(1:k,length.out=length(ids)));f}
strata<-interaction(z$hospital,z$group,drop=TRUE);y<-as.integer(z$group=='HCW');preds<-list()
for(rr in 1:3){fold<-makefold(strata)
 for(k in 1:5){tr<-which(fold!=k);te<-which(fold==k);inn<-makefold(strata[tr])
  for(sp in c('Hospital_gender','Plus_mean_annoyance','Plus_relative_profile')){
   ff<-c('hospital','gender',if(sp!='Hospital_gender')'SA_mean',if(sp=='Plus_relative_profile')cols)
   if(sp!='Plus_relative_profile'){
    zz<-z;zz$role_binary<-y;fit<-glm(reformulate(ff,'role_binary'),zz[tr,],family=binomial());p<-predict(fit,zz[te,],type='response')
   }else{
    xx<-model.matrix(reformulate(ff),z)[,-1,drop=FALSE];pen<-as.integer(colnames(xx)%in%cols)
    fit<-cv.glmnet(xx[tr,,drop=FALSE],y[tr],family='binomial',alpha=0,penalty.factor=pen,foldid=inn,type.measure='deviance',nlambda=40)
    p<-as.numeric(predict(fit,xx[te,,drop=FALSE],s='lambda.min',type='response'))
   }
   preds[[length(preds)+1]]<-tibble(repeat_id=rr,fold=k,model=sp,resp_id=z$resp_id[te],observed=y[te],probability=as.numeric(p))
  }
 }
}
pred<-bind_rows(preds);save_table(pred,a,'role_classification_predictions')
auc<-function(y,p){n1<-sum(y==1);n0<-sum(y==0);(sum(rank(p)[y==1])-n1*(n1+1)/2)/(n1*n0)}
perf<-pred%>%group_by(model)%>%summarise(AUC=auc(observed,probability),balanced_accuracy=(mean(probability[observed==1]>=.5)+mean(probability[observed==0]<.5))/2,Brier=mean((observed-probability)^2),.groups='drop');save_table(perf,a,'role_classification_performance')
prof<-z%>%group_by(group)%>%summarise(across(all_of(cols),mean),.groups='drop')%>%pivot_longer(all_of(cols),names_to='feature',values_to='relative_mean')%>%mutate(source=factor(source_labels[match(feature,cols)],levels=rev(source_labels)))
save_table(prof,a,'relative_source_profiles')
# Hospital controls for the new profile claim.
inter<-bind_rows(lapply(cols,function(y)robust(lm(reformulate(c('group*wave','hospital','gender'),y),z))%>%filter(term=='groupHCW:waveLater')%>%mutate(source=source_labels[match(y,cols)])))%>%fdr()
save_table(inter,a,'relative_role_wave_interactions')
hospital_results<-list();within_effects<-list();transfer<-list()
for(hosp in levels(z$hospital)){
 zz<-droplevels(z[z$hospital==hosp,]);YY<-as.matrix(zz[cols]);XX0<-model.matrix(~gender,zz);XX<-model.matrix(~gender+group,zz)
 fstat<-function(xp){s0<-sum(lm.fit(XX0,YY)$residuals^2);s1<-sum(lm.fit(xp,YY)$residuals^2);(s0-s1)/(s1/(nrow(YY)-ncol(xp)))}
 obs<-fstat(XX);idsplit<-split(seq_len(nrow(zz)),zz$gender,drop=TRUE)
 pp<-replicate(1000,{ii<-seq_len(nrow(zz));for(ids in idsplit)ii[ids]<-sample(ids,length(ids));xp<-XX;xp[,'groupHCW']<-XX[ii,'groupHCW'];fstat(xp)})
 hospital_results[[length(hospital_results)+1]]<-tibble(hospital=hosp,n=nrow(zz),pseudo_F=obs,p=(1+sum(pp>=obs))/1001)
 within_effects[[length(within_effects)+1]]<-bind_rows(lapply(cols,function(v)robust(lm(reformulate(c('group','gender'),v),zz))%>%filter(term=='groupHCW')%>%mutate(hospital=hosp,source=source_labels[match(v,cols)])))
 train<-which(z$hospital!=hosp);test<-which(z$hospital==hosp);inner<-makefold(z$group[train])
 for(sp in c('Mean_and_gender','Relative_profile')){
  ff<-c('gender','SA_mean',if(sp=='Relative_profile')cols)
  if(sp=='Mean_and_gender'){
   fit<-glm(reformulate(ff,'I(group=="HCW")'),z[train,],family=binomial());pr<-predict(fit,z[test,],type='response')
  }else{
   xx<-model.matrix(reformulate(ff),z)[,-1,drop=FALSE];pen<-as.integer(colnames(xx)%in%cols)
   fit<-cv.glmnet(xx[train,,drop=FALSE],y[train],family='binomial',alpha=0,penalty.factor=pen,foldid=inner,type.measure='deviance',nlambda=40)
   pr<-as.numeric(predict(fit,xx[test,,drop=FALSE],s='lambda.min',type='response'))
  }
  transfer[[length(transfer)+1]]<-tibble(test_hospital=hosp,model=sp,n=length(test),AUC=auc(y[test],pr),balanced_accuracy=(mean(pr[y[test]==1]>=.5)+mean(pr[y[test]==0]<.5))/2,Brier=mean((y[test]-pr)^2))
 }
}
hr<-bind_rows(hospital_results)%>%mutate(p_holm=p.adjust(p,'holm'));save_table(hr,a,'within_hospital_profile_tests');save_table(bind_rows(within_effects),a,'within_hospital_relative_sources');save_table(bind_rows(transfer),a,'leave_hospital_out_classification')
