source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages(library(glmnet))
a<-new_analysis('analysis_05_salience_prediction');set.seed(230917)
h<-byrole$HCW
sal<-bind_rows(lapply(1:10,function(i){r<-cor.test(h[[salience_cols[i]]],h[[source_cols[i]]],method='spearman',exact=FALSE);tibble(source=source_labels[i],n=nrow(h),frequency_mean=mean(h[[salience_cols[i]]]),annoyance_mean=mean(h[[source_cols[i]]]),rho=unname(r$estimate),p=r$p.value)})) %>% fdr();save_table(sal,a,'salience_annoyance')
makefold<-function(h,k=5){f<-integer(length(h));for(ids in split(seq_along(h),h,drop=TRUE))f[ids]<-sample(rep(seq_len(k),length.out=length(ids)));f}
prediction<-list();tuning<-list()
for(g in names(byrole)){
 z<-droplevels(byrole[[g]]);ct<-control(g)
 blocks<-list(Baseline=character(),Source_annoyance=source_cols,Source_families=families)
 if(g=='HCW')blocks<-c(blocks,list(Source_frequency=salience_cols,Frequency_x_annoyance=product_cols,Frequency_and_annoyance=c(salience_cols,source_cols)))
 for(repeat_id in 1:3){fold<-makefold(z$hospital)
  for(y in c('PNL_common','SEA'))for(k in 1:5){
   train<-which(fold!=k);test<-which(fold==k);inner<-makefold(z$hospital[train])
   for(block in names(blocks)){
    if(block=='Baseline'){
     fit<-lm(reformulate(ct,y),z[train,]);pred<-predict(fit,z[test,]);lam<-NA_real_
    }else{
     X<-model.matrix(reformulate(c(ct,blocks[[block]])),z)[,-1,drop=FALSE]
     pen<-as.integer(colnames(X)%in%blocks[[block]])
     fit<-cv.glmnet(X[train,,drop=FALSE],z[[y]][train],alpha=0,penalty.factor=pen,foldid=inner,nlambda=40,standardize=TRUE,type.measure='mse')
     pred<-as.numeric(predict(fit,X[test,,drop=FALSE],s='lambda.min'));lam<-fit$lambda.min
    }
    prediction[[length(prediction)+1]]<-tibble(group=g,outcome=y,repeat_id=repeat_id,fold=k,model=block,resp_id=z$resp_id[test],observed=z[[y]][test],predicted=as.numeric(pred),training_mean=mean(z[[y]][train]))
    tuning[[length(tuning)+1]]<-tibble(group=g,outcome=y,repeat_id=repeat_id,fold=k,model=block,lambda=lam)
   }
  }
 }
}
pred<-bind_rows(prediction);save_table(pred,a,'outer_predictions');save_table(bind_rows(tuning),a,'ridge_tuning')
perf<-pred %>% group_by(group,outcome,model) %>% summarise(predictions=n(),RMSE=sqrt(mean((observed-predicted)^2)),MAE=mean(abs(observed-predicted)),CV_R2=1-sum((observed-predicted)^2)/sum((observed-training_mean)^2),.groups='drop')
base<-perf %>% filter(model=='Baseline') %>% select(group,outcome,baseline_RMSE=RMSE)
perf<-left_join(perf,base,by=c('group','outcome')) %>% mutate(RMSE_improvement=baseline_RMSE-RMSE)
save_table(perf,a,'prediction_performance')
rep_perf<-pred %>% group_by(group,outcome,model,repeat_id) %>% summarise(RMSE=sqrt(mean((observed-predicted)^2)),.groups='drop');save_table(rep_perf,a,'prediction_by_repeat')
