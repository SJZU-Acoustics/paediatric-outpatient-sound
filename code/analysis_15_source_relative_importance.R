source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({library(relaimpo);library(glmnet);library(patchwork)})
select<-dplyr::select;filter<-dplyr::filter
a<-new_analysis("analysis_15_source_relative_importance");set.seed(231015)
family_labels<-c(SA_human='Human voices',SA_media='Media playback',SA_operations='Operational sounds',SA_outdoor='Outdoor environment')
family_index<-c(rep('SA_human',3),rep('SA_media',2),rep('SA_operations',4),'SA_outdoor')
decompose<-function(cv,ctrl,cols){r<-calc.relimp(cv,type='lmg',rela=FALSE,always=ctrl);list(lmg=r@lmg[cols],R2=r@R2)}
run_block<-function(z,g,y,cols,block_name){
 fam<-setNames(family_index,cols)
 X<-model.matrix(reformulate(c(control(g),cols)),z)[,-1,drop=FALSE];ctrl<-setdiff(colnames(X),cols);d<-data.frame(y=z[[y]],X,check.names=FALSE)
 base<-decompose(cov(d),ctrl,cols);shares<-base$lmg/sum(base$lmg)
 famsum<-tapply(base$lmg,fam[cols],sum)[families];famshare<-famsum/sum(famsum)
 boot_src<-matrix(NA_real_,1000,length(cols));boot_fam<-matrix(NA_real_,1000,length(families));draws<-0;failed<-0
 while(draws<1000){ii<-stratified_indices(z);bb<-tryCatch(decompose(cov(d[ii,]),ctrl,cols),error=function(e)NULL);if(is.null(bb)){failed<-failed+1;next};draws<-draws+1;boot_src[draws,]<-bb$lmg/sum(bb$lmg);fs<-tapply(bb$lmg,fam[cols],sum)[families];boot_fam[draws,]<-fs/sum(fs)}
 src<-tibble(group=g,outcome=y,block=block_name,predictor=cols,label=source_labels,family=unname(fam[cols]),lmg=unname(base$lmg),share=unname(shares),low=apply(boot_src,2,quantile,.025),high=apply(boot_src,2,quantile,.975),p_rank_first=colMeans(boot_src==apply(boot_src,1,max)),block_R2=sum(base$lmg),full_R2=base$R2,n=nrow(z),failed_draws=failed)
 famt<-tibble(group=g,outcome=y,block=block_name,family=families,label=unname(family_labels[families]),lmg=unname(famsum),share=unname(famshare),low=apply(boot_fam,2,quantile,.025),high=apply(boot_fam,2,quantile,.975),p_rank_first=colMeans(boot_fam==apply(boot_fam,1,max)),block_R2=sum(base$lmg),full_R2=base$R2,n=nrow(z))
 list(src=src,fam=famt,boot_fam=data.frame(group=g,outcome=y,block=block_name,draw=1:1000,boot_fam%>%`colnames<-`(families)))
}
src<-list();famt<-list();draws<-list()
for(g in names(byrole))for(y in c('PNL_common','SEA')){
 z<-droplevels(byrole[[g]])
 r<-run_block(z,g,y,source_cols,'annoyance');src[[length(src)+1]]<-r$src;famt[[length(famt)+1]]<-r$fam;draws[[length(draws)+1]]<-r$boot_fam
 if(g=='HCW'){r<-run_block(z,g,y,product_cols,'frequency_x_annoyance');src[[length(src)+1]]<-r$src;famt[[length(famt)+1]]<-r$fam;draws[[length(draws)+1]]<-r$boot_fam}
}
src<-bind_rows(src);famt<-bind_rows(famt);save_table(src,a,'source_lmg_shares');save_table(famt,a,'family_lmg_shares');save_table(bind_rows(draws),a,'family_share_bootstrap_draws')
# Transportability of the source information: train on the other sizeable hospitals, test on one held out, no hospital term.
makefold<-function(h,k=5){f<-integer(length(h));for(ids in split(seq_along(h),h,drop=TRUE))f[ids]<-sample(rep(seq_len(k),length.out=length(ids)));f}
transfer<-list()
for(g in names(byrole)){
 z<-droplevels(byrole[[g]]);ct<-setdiff(control(g),'hospital')
 for(hosp in levels(z$hospital)){
  train<-which(z$hospital!=hosp);test<-which(z$hospital==hosp);ztr<-droplevels(z[train,]);ctt<-usable_controls(ztr,ct)
  X<-model.matrix(reformulate(c(ctt,source_cols)),z)[,-1,drop=FALSE];pen<-as.integer(colnames(X)%in%source_cols)
  for(y in c('PNL_common','SEA')){
   base<-lm(reformulate(ctt,y),ztr);pb<-predict(base,z[test,]);obs<-z[[y]][test]
   inner<-makefold(ztr$hospital)
   fit<-cv.glmnet(X[train,,drop=FALSE],z[[y]][train],alpha=0,penalty.factor=pen,foldid=inner,nlambda=40,standardize=TRUE,type.measure='mse')
   ps<-as.numeric(predict(fit,X[test,,drop=FALSE],s='lambda.min'))
   rm<-function(p)sqrt(mean((obs-p)^2));rc<-function(p)sqrt(mean(((obs-p)-mean(obs-p))^2))
   transfer[[length(transfer)+1]]<-tibble(group=g,outcome=y,test_hospital=hosp,n_test=length(test),n_train=length(train),baseline_RMSE=rm(pb),source_RMSE=rm(ps),improvement=rm(pb)-rm(ps),baseline_RMSE_recentred=rc(pb),source_RMSE_recentred=rc(ps),improvement_recentred=rc(pb)-rc(ps),test_SD=sd(obs))
  }
 }
}
transfer<-bind_rows(transfer);save_table(transfer,a,'leave_hospital_out_prediction')
