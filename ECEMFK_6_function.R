
##** data **##

#Input: data, composition, processing from MySQL "db_ec_bto"  Output: arranged data
fn.data.arrange<-function(data, comp, proc){
  procdind<-data$BTO_proc_id
  #comp编号与行数不同，故需如此
  dircomp<-comp[which(comp$BTO_id==proc$BTO_id[procdind[1]]),-1]
  for(i in 2:length(procdind)){
    dircomp<-rbind(dircomp,comp[which(comp$BTO_id==proc$BTO_id[procdind[i]]),-1])
  }
  dircomp<-dircomp[,1:10]
  
  dirproc<-proc[procdind,c(2:4,6,7,13)]
  
  dirjoint<-cbind(dircomp,data[,c(1,2,4)],dirproc)
  
  colnames(dirjoint)[11]<-"E"; colnames(dirjoint)[13]<-"ECs"
  colnames(dirjoint)[15]<-"calcinT"; colnames(dirjoint)[16]<-"calcint"
  colnames(dirjoint)[17]<-"sinterT"; colnames(dirjoint)[18]<-"sintert"
  dirjoint$T_K<-round(dirjoint$T_K,0)
  dirjoint$E<-round(dirjoint$E,1)
  dirjoint$ECs<-round(dirjoint$ECs,4)
  # scalecT<-(dirjoint$calcinT-min(dirjoint$calcinT,na.rm = T))/(max(dirjoint$calcinT,na.rm = T)-min(dirjoint$calcinT,na.rm = T))
  # scalect<-(dirjoint$calcint-min(dirjoint$calcint,na.rm = T))/(max(dirjoint$calcint,na.rm = T)-min(dirjoint$calcint,na.rm = T))
  # scalesT<-(dirjoint$sinterT-min(dirjoint$sinterT,na.rm = T))/(max(dirjoint$sinterT,na.rm = T)-min(dirjoint$sinterT,na.rm = T))
  # scalest<-(dirjoint$sintert-min(dirjoint$sintert,na.rm = T))/(max(dirjoint$sintert,na.rm = T)-min(dirjoint$sintert,na.rm = T))
  # dirjoint$cTpt<-scalecT+scalect
  # dirjoint$cTmt<-scalecT*scalect
  # dirjoint$cTdt<-dirjoint$calcinT/dirjoint$calcint
  # dirjoint$sTpt<-scalesT+scalest
  # dirjoint$sTmt<-scalesT*scalest
  # dirjoint$sTdt<-dirjoint$sinterT/dirjoint$sintert
  levels(factor(dirjoint$proc_method)) #查看工艺类型，不要SPS和two-step sintering
  if(length(which(dirjoint$proc_method=="SPS"))!=0){
    dirjoint<-dirjoint[-which(dirjoint$proc_method=="SPS"),]
  }
  dirjoint<-dirjoint[-which(dirjoint$proc_method=="two-step sintering"),]
  return(dirjoint)
}

#run electrocal-fea.R import fn.data.features for composition features
#Input:data and data for scale  Output: data with features
fn.data.withf<-function(data, scaledata){
  dirf<-fn.data.features(data)
  #scale统一用scaledata的
  scalecT<-(data$calcinT-min(scaledata$calcinT,na.rm = T))/(max(scaledata$calcinT,na.rm = T)-min(scaledata$calcinT,na.rm = T))
  scalect<-(data$calcint-min(scaledata$calcint,na.rm = T))/(max(scaledata$calcint,na.rm = T)-min(scaledata$calcint,na.rm = T))
  scalesT<-(data$sinterT-min(scaledata$sinterT,na.rm = T))/(max(scaledata$sinterT,na.rm = T)-min(scaledata$sinterT,na.rm = T))
  scalest<-(data$sintert-min(scaledata$sintert,na.rm = T))/(max(scaledata$sintert,na.rm = T)-min(scaledata$sintert,na.rm = T))
  dirf$cTpt<-scalecT+scalect
  dirf$cTmt<-scalecT*scalect
  dirf$cTdt<-dirf$calcinT/dirf$calcint
  dirf$sTpt<-scalesT+scalest
  dirf$sTmt<-scalesT*scalest
  dirf$sTdt<-dirf$sinterT/dirf$sintert
  # unique #
  dirf<-anti_join(dirf,dirf[duplicated(dirf[,-c(13,19)]),],by=colnames(dirf)[-c(13,19)])
  return(dirf)
}

##**********##



##** Algrithm for generating fake data **##
# Kriging model. Input: data (ECs at col 3), scale of θ, p, noise (#33 or nugget)
krigm<-function(dat,t,p,n,sseed){
  set.seed(sseed)
  if(length(n)==1){
    cvhkm<-km(formula = ~1,design = as.data.frame(dat[,-3]),
              response = dat[,3],covtype = "powexp",
              control = list(trace=F),
              lower = c(t,1e-10),
              nugget = n)
  }else{
    cvhkm<-km(formula = ~1,design = as.data.frame(dat[,-3]),
              response = dat[,3],covtype = "powexp",
              control = list(trace=F),
              lower = c(t,1e-10),
              noise.var = n)
  }
  return(cvhkm)
}

# SVR predictions. Input: data (ECs at col 3) for train, data for test, parameters  Output: predictions on test and train data
svrpre <- function(train_data, test_data, params) {
  bst <- svm(ECs~.,data=train_data,type="eps-regression",kernel="radial",
                   cost=params[1],gamma=params[2])  
  # 使用模型进行预测  
  pretr <- predict(bst, newdata = train_data)  
  prete <- predict(bst, newdata = test_data)  
  return(list(data.frame(test_data[,3],prete),data.frame(train_data[,3],pretr))) 
}

# RF predictions. Input: data (ECs at col 3) for train, data for test, parameters  Output: predictions on test and train data
rfpre <- function(train_data, test_data, params) {
  bst <- randomForest(ECs~.,data=train_data,ntree=params[1],mtry=params[2])  
  # 使用模型进行预测  
  pretr <- predict(bst, newdata = train_data)  
  prete <- predict(bst, newdata = test_data)  
  return(list(data.frame(test_data[,3],prete),data.frame(train_data[,3],pretr))) 
}

# XGB predictions. Input: data (ECs at col 3) for train, data for test, parameters  Output: predictions on test and train data
xgbpre <- function(train_data, test_data, params) {
  x_train <- as.matrix(train_data[, -3])  
  y_train <- as.numeric(train_data[, 3])  
  x_test <- as.matrix(test_data[, -3])  
  # xgb_params是一个包含XGBoost参数的列表
  xgb_params <- list(  
    objective = "reg:squarederror",
    eta = 0.3,  
    max_depth = params[1],  
    subsample = params[2],
    nrounds = params[3],  
    eval_metric = "mae"  
  )  
  # 使用xgb.train训练模型  
  bst <- xgb.train(params = xgb_params,  
                   data = xgb.DMatrix(x_train, label = y_train),  
                   nrounds = xgb_params$nrounds)  
  # 使用模型进行预测  
  pretr <- predict(bst, newdata = xgb.DMatrix(x_train))  
  prete <- predict(bst, newdata = xgb.DMatrix(x_test))  
  return(list(data.frame(test_data[,3],prete),data.frame(train_data[,3],pretr))) 
} 

# ANN predictions. Input: data (ECs at col 3) for train, data for test, parameters  Output: predictions on test and train data
annpre <- function(train_data, test_data, params) {    
  
  train_x <- as.matrix(train_data[, -3])    
  train_y <- as.numeric(train_data[, 3])    
  test_x <- as.matrix(test_data[, -3])    
  
  # 提取ANN参数    
  hidden_units <- params[1]    
  batch_size <- params[2]    
  
  # 构建模型    
  model <- keras_model_sequential(input_shape = ncol(train_x)) %>%    
    layer_dense(units = hidden_units, activation = 'relu') %>%    
    # layer_dropout(rate = 0.3) %>%  # 添加dropout层
    layer_dense(units = 64, activation = 'relu') %>%
    # layer_dropout(rate = 0.3) %>%  # 添加dropout层
    layer_dense(units = 128, activation = 'relu') %>%
    layer_dense(units = 64, activation = 'relu') %>%
    layer_dense(units = 32, activation = 'relu') %>%
    layer_dense(units = 1, activation = 'linear')  # 回归问题的输出层使用线性激活函数    
  
  # 编译模型    
  model %>% compile(    
    loss = 'mean_squared_error',    
    optimizer = 'adam',    
    metrics = c('mean_squared_error')    
  )    
  
  # 训练模型    
  history <- model %>% fit(    
    train_x, train_y,    
    epochs = 500,    
    batch_size = batch_size,    
    validation_split = 0.2,  # 假设20%的数据作为验证集    
    verbose = 2  # 不输出训练过程的日志信息    
  )    
  
  # 使用模型对测试集进行预测    
  pretr <- model %>% predict(train_x)  
  prete <- model %>% predict(test_x)   
  
  # 将预测结果和原始数据合并返回  
  return(list(data.frame(test_data[,3], prete), data.frame(train_data[,3], pretr)))   
  
}


#Input: data, tuned parameters, seed and fold number   Output: predictions for test and train data, corresponding key of data
krig10cv<-function(dat, para, sf){
  dirm<-unique(dat[,-c(11:13)])      #in materials space
  set.seed(sf[1])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*sf[2]):(dim10*(sf[2]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  dirfcv2<-datr[-((1+dim10*sf[2]):(dim10*(sf[2]+1))),]
  indirfcv2<-semi_join(dat,dirfcv2)[,11:18]
  indirfcv2k<-semi_join(dat,dirfcv2)[,19]
  krigcvm<-try(krigm(indirfcv2,para[1],p,rep(para[2],dim(indirfcv2)[1]),5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(indirfcv1)[1]);pretr<-rep(NA,dim(indirfcv2)[1])
    preteva<-rep(NA,dim(indirfcv1)[1]);pretrva<-rep(NA,dim(indirfcv2)[1])
  }else{
    pretr<-predict(krigcvm,indirfcv2[,-3],type="SK")$mean
    pretrva<-predict(krigcvm,indirfcv2[,-3],type="SK")$sd
    prete<-predict(krigcvm,indirfcv1[,-3],type="SK")$mean
    preteva<-predict(krigcvm,indirfcv1[,-3],type="SK")$sd
  }
  return(list(data.frame(indirfcv1[,3],prete,preteva,indirfcv1k),data.frame(indirfcv2[,3],pretr,pretrva,indirfcv2k)))
}

#Input: scale of θ, nugget, seed and fold of 10-fold CV  Output: predictions
fn.gen.krig10<-function(psf){
  cv10e<-try(krig10cv(indirfs[,-19],psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("gekrig/gk10pte6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("gekrig/gk10ptr6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}

#Input: model function, data, tuned parameters, seed and fold number   Output: predictions for test and train data, corresponding key of data
model10cv<-function(mfunc, dat, para, sf){
  dirm<-unique(dat[,-c(11:13)])      #in materials space
  set.seed(sf[1])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*sf[2]):(dim10*(sf[2]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  dirfcv2<-datr[-((1+dim10*sf[2]):(dim10*(sf[2]+1))),]
  indirfcv2<-semi_join(dat,dirfcv2)[,11:18]
  indirfcv2k<-semi_join(dat,dirfcv2)[,19]
  mfpres<-try(mfunc(indirfcv2,indirfcv1,para))
  if ('try-error' %in% class(mfpres)) {
    prete<-rep(NA,dim(indirfcv1)[1]);pretr<-rep(NA,dim(indirfcv2)[1])
  }else{
    pretr<-mfpres[[2]]
    prete<-mfpres[[1]]
  }
  return(list(cbind(prete,indirfcv1k),cbind(pretr,indirfcv2k)))
}

#Input: cost, gamma, seed and fold of 10-fold CV  Output: predictions
fn.gen.svr10<-function(psf){
  cv10e<-try(model10cv(svrpre,indirfs[,-19],psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("gesvr/gs10pte6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("gesvr/gs10ptr6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}


#Input: ntree, mtry, seed and fold of 10-fold CV  Output: predictions
fn.gen.rf10<-function(psf){
  cv10e<-try(model10cv(rfpre,indirfs[,-19],psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("gerf/gr10pte6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("gerf/gr10ptr6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}

#Input: max_depth, subsample, nrounds and fold of 10-fold CV  Output: predictions
fn.gen.xgb10<-function(psf){
  cv10e<-try(model10cv(xgbpre,indirfs[,-19],psf[1:3],psf[4:5]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("gexgb/gx10pte6fm_", psf[1], "_", psf[2], "_", psf[3],"_", psf[4], psf[5], ".csv", sep = "")
  fnm2<-paste("gexgb/gx10ptr6fm_", psf[1], "_", psf[2], "_", psf[3],"_", psf[4], psf[5], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}

#normalize
indirfsn<-indirfs
for(i in c(11,12,14:18)){
  indirfsn[,i]<-(indirfsn[,i]-min(indirfsn[,i])) / (max(indirfsn[,i])-min(indirfsn[,i]))
}

#Input: hidden units, batch size, seed and fold of 10-fold CV  Output: predictions
fn.gen.ann10<-function(psf){
  cv10e<-try(model10cv(annpre,indirfsn[,-19],psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("geann/ga10pte6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("geann/ga10ptr6fm_", psf[1], "_", psf[2],"_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}


#Input: prediction lists in 10-fold CV and parameters matrix  Output:10-fold CV MAEs for parameters
fn.cv10mae<-function(plist, pmatr){
  cve10m<-c()
  for(i in 1:length(plist)){
    cve10m<-c(cve10m, mean(abs(plist[[i]][[1]][,2]-plist[[i]][[1]][,1])))
  }
  cv10m<-matrix(ncol=ncol(pmatr))
  for(i in 1:(length(plist)/10)){
    mmae<-mean(cve10m[((i-1)*10+1):(i*10)],na.rm=T)
    cv10m<-rbind(cv10m,c(pmatr[(i*10),-ncol(pmatr)],mmae))
  }
  cv10m<-cv10m[-1,]
  return(cv10m)
}

#Input: 10-fold CV MAEs for parameters  Output:best parameters
fn.cv10bp<-function(pmaes){
  cv10m<-matrix(ncol=ncol(pmaes)+5)
  for(i in 1:(dim(pmaes)[1]/5)){
    mmaes<-mean(pmaes[((i-1)*5+1):(i*5),ncol(pmaes)],na.rm=T)
    cv10m<-rbind(cv10m,c(pmaes[(i*5),-ncol(pmaes)],pmaes[((i-1)*5+1):(i*5),ncol(pmaes)],mmaes))
  }
  cv10m<-cv10m[-1,]
  cv10bp<-cv10m[which.min(cv10m[,ncol(cv10m)]),]
  cv10bp<-cv10bp[-(ncol(pmaes)-1)]
  return(cv10bp)
}

#Input: data.frame with name, data, mean of data  Output: violin plot
fn.violinplotcv10<-function(dataf){
  ggplot(dataf, aes(x=V1, y=V2)) +
  geom_violin(aes(linetype=NA,fill=V1),alpha=0.5,position=position_dodge(0.6),width=1.2)+
  geom_point(aes(x=V1,y=V3),shape=17,size=3,color=rgb(0.4,0.4,0.4))+
  coord_flip()+
  labs(y="CVE (10-fold MAE)",x="")+
  theme_bw(base_size = 20)+
  theme(legend.position = "none",panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),axis.text=element_text(color="black",size=16),
        axis.title=element_text(face="bold"))
}

#Input: seed   Output: predictions on generated data
fn.gendata<-function(i){
  set.seed(i)
  gens<-rfpre(indirfs[,11:18],uncolocate[,11:18],rfbp[1:2])
  return(gens[[1]][,2])
}

#Input: seed   Output: predictions on generated data
fn.gendata.o<-function(i){
  genm<-krigm(indirfs[,11:18],1e-10,p,1e-7,i)  #1
  gens<-predict(genm,uncolocate[,c(11,12,14:18)],type="SK")$mean  #1
  return(gens)
}

#Input: predictions on generated data  Output: augmented indirfs
fn.gen.aug<-function(gendats){
  genunco<-gendats[[1]]
  for (i in 2:4) {
    genunco<-rbind(genunco,gendats[[i]])
  }
  genunc<-apply(genunco,2,mean)
  uncofake<-cbind(uncolocate[,1:12],genunc,uncolocate[,14:18]) #1
  colnames(uncofake)[13]<-"ECs"
  return(rbind(indirfs[,-19],uncofake))
}

#
fn.plot.par2<-function(x,y,xlim,ylim,xlab,ylab,mean){
  plot(x=dirfs[,13],y=nestin2,pch=21,bg=rgb(240, 255, 240, maxColorValue = 255),
       col= rgb(0, 139, 69, maxColorValue = 255), cex = 1.2,
       xlim = c(-0.02,0.6), ylim = c(-0.02,0.6),
       xlab="Direct Data (1e-6K▪m/V)",ylab="Indirect Data (1e-6K▪m/V)",
       cex.lab=1.3,font.lab=2,mgp=c(2.4,1,0),
       main="Co-located Data",cex.main=1.5,font.axis=2)
  axis(1,lwd.ticks=2)
  axis(2,lwd.ticks=2)
  box(lwd=2)
  abline(0,1,lwd=2,col=rgb(0, 134, 139, maxColorValue = 255))
}

fn.plot.par3<-function(x,y1,y2,lim,xlab,ylab){
  plot(x,y=c(y1,y2),
       pch=c(rep(1,length(y1)),rep(2,length(y2))),
       col= c(rep("red",length(y1)),rep("blue",length(y2))), cex = 1.2,
       xlim = lim, ylim = lim,
       xlab=xlab, ylab=ylab,
       cex.lab=1.3,font.lab=2,mgp=c(2.4,1,0),font.axis=2)
  axis(1,lwd.ticks=2)
  axis(2,lwd.ticks=2)
  box(lwd=2)
  abline(0,1,lwd=2)
}

#Input: once CV prediction lists  Output: parity plot of train and test data with R2
fn.plot.cvpar<-function(cvls){
  tr<-c(); ptr<-c(); te<-c(); pte<-c()
  for(j in 1:10){
    tr<-c(tr,cvls[[j]][[2]][,1])
    ptr<-c(ptr,cvls[[j]][[2]][,2])
    te<-c(te,cvls[[j]][[1]][,1])
    pte<-c(pte,cvls[[j]][[1]][,2])
  }
  pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
  fn.plot.par3(x=c(tr,te),y1=ptr,y2=pte,lim=c(-0.06,0.81),xlab="Measured Data (1e-6K▪m/V)",ylab="Predicted Data (1e-6K▪m/V)")
  text(0.15,0.77,bquote(paste("R"^2 == .(pter2))),cex=3,col="blue")
}

# fn.plot.gpar3 <- function(x, y1, y2, lim, xlab, ylab, cr2) {    
#   # 创建一个数据框，以便在 ggplot2 中使用    
#   df <- data.frame(    
#     x = x,    
#     y = c(y1, y2),  
#     z = factor(c(rep("tr", length(y1)), rep("te", length(y2))), levels = c("tr", "te"))  # 明确设置因子水平  
#   )    
#   
#   # 使用 ggplot2 绘图    
#   ggplot(df, aes(x = x, y = y, color = z)) +    
#     geom_point(shape = 1, size = 3, fill = NA) +   #1
#     geom_point(size = 3) +
#     scale_color_manual(values = c("red", "blue"),  # 手动设置颜色值，与因子的水平顺序一致    
#                        labels = c("tr", "te")) +  
#     geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线    
#     scale_x_continuous(limits = lim, name = xlab) +    
#     scale_y_continuous(limits = lim, name = ylab) +   
#     theme_bw(base_size = 27) +  
#     theme(legend.position = "none",  
#           panel.grid.major = element_blank(),  
#           panel.grid.minor = element_blank(),  
#           axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),  
#           axis.title = element_text(face = "bold", family = "serif"),  
#           axis.ticks.length = unit(-0.25, "cm"),  
#           plot.margin = unit(c(0, 0.1, 0, 0), "cm"))+
#     annotate("text", x = 0.15, y = 0.67, label = bquote(paste("R"^2 == .(cr2))),
#              color = "blue", size = 13, family = "serif")
# }

fn.plot.gpar3 <- function(x, y1, y2, lim, xlab, ylab, named, cr2) {    
  # 创建一个数据框，以便在 ggplot2 中使用    
  df <- data.frame(    
    x = x,    
    y = c(y1, y2),  
    z = factor(c(rep("tr", length(y1)), rep("te", length(y2))), levels = c("tr", "te"))  # 明确设置因子水平  
  )    
  
  # 使用 ggplot2 绘图    
  ggplot(df, aes(x = x, y = y, color = z)) + 
    geom_point(data = subset(df, z == "tr"), aes(color = z), alpha=0.5, size = 2.3, shape=16) +
    geom_point(data = subset(df, z == "te"), aes(color = z), alpha=0.5, size = 4.6, shape=16) +
    scale_color_manual(values = c("#C82423", "#3480B8"),  # 手动设置颜色值，与因子的水平顺序一致    
                       labels = c("tr", "te")) +  
    geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线    
    theme_bw(base_size = 24)+
    theme(legend.position = "none",
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_blank(),  # 移除默认边框
          axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
          axis.text = element_text(color="black", size=19.2, family="sans"),
          axis.title = element_text(family="sans"),
          axis.title.x = element_text(margin = ggplot2::margin(t = 0), hjust = 0.5),
          axis.ticks.length=unit(0.24, "cm"),
          axis.ticks = element_line(linewidth = 0.75),
          plot.margin = unit(c(0.3, 0.65, -0.1, 0), "cm"))+
    # 添加次刻度线（需要ggh4x包）
    scale_y_continuous(limits = lim, name = ylab,
                       breaks = c(0, 0.25, 0.5), labels = c("0", "0.25", "0.5"),
                       guide = guide_axis(minor.ticks = TRUE),minor_breaks = waiver()) +
    scale_x_continuous(limits = lim, name = xlab, 
                       breaks = c(0, 0.25, 0.5), labels = c("0", "0.25", "0.5"),
                       guide = guide_axis(minor.ticks = TRUE),minor_breaks = waiver()) +
    theme(ggh4x.axis.ticks.length.minor=rel(1/2))+
    annotate("text", x = 0.17, y = 0.65, label = named,
             color = "#3480B8", size = 7.1, family = "sans")+
    annotate("text", x = 0.17, y = 0.57, label = bquote(paste("R"^2 == .(cr2))),
             color = "#3480B8", size = 7.1, family = "sans")
}

fn.plot.gpar2 <- function(x, y, lim, xlab, ylab) {    
  # 创建一个数据框，以便在 ggplot2 中使用    
  df <- data.frame(    
    x = x,    
    y = y)    
  
  # 使用 ggplot2 绘图    
  ggplot(df, aes(x = x, y = y)) +    
    geom_point(shape = 21, size = 3, fill = NA, color="blue") +   
    geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线    
    scale_x_continuous(limits = lim, name = xlab) +    
    scale_y_continuous(limits = lim, name = ylab) +   
    theme_bw(base_size = 27) +  
    theme(legend.position = "none",  
          panel.grid.major = element_blank(),  
          panel.grid.minor = element_blank(),  
          axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),  
          axis.title = element_text(face = "bold", family = "serif"),  
          axis.ticks.length = unit(-0.25, "cm"),  
          plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
}
##**********##



##** 10-fold CV determines parameters **##

# MuFiCoKmodel. Input: data, parameter and seed Output: nestdesign and model
mfcm<-function(dtdata,intdata,t1,t2,p1,p2,n1,n2,sseed){
  #nest design
  dtdat<-as.matrix(dtdata[,-3])
  intdat<-as.matrix(intdata[,-3])
  tnest<-NestedDesignBuild(design = list(intdat,dtdat))
  #response
  dres<-dtdata[,3]
  lownest<-as.data.frame(tnest$PX) #function bug, lowdata may larger in this case, so
  inres<-c()
  for (g in 1:dim(lownest)[1]) {
    inrese<-subset(intdata,E==lownest[g,1]&T_K==lownest[g,2]&intdata[,4]==lownest[g,3]&
                     intdata[,5]==lownest[g,4]&intdata[,6]==lownest[g,5]&
                     intdata[,7]==lownest[g,6]&intdata[,8]==lownest[g,7])[1,3]
    inres<-c(inres,as.numeric(inrese))
  }
  #Kriging model
  set.seed(sseed)
  kmodel<-MuFicokm(formula = list(~1,~1+.),MuFidesign = tnest,
                   response = list(inres,dres),nlevel = 2,
                   # covtype = "gauss",
                   # lower = list(c(t1),c(t2)),
                   covtype = "powexp",
                   formula.rho = list(~1,~1+.),
                   lower = list(c(t1,1e-10),c(t2,1e-10)),
                   # upper = list(c(10,2),c(10,2)),
                   nugget= list(n1,n2),
                   control = list(trace=F)
                   #nugget.estim = T
  )
  return(list(tnest,kmodel))
}

#noise.var version of mfcm
prem<-function(dtdata,intdata,t1,t2,p1,p2,n1,n2,sseed){
  #nest design
  dtdat<-as.matrix(dtdata[,-3])
  intdat<-as.matrix(intdata[,-3])
  tnest<-NestedDesignBuild(design = list(intdat,dtdat))
  #response
  dres<-dtdata[,3]
  lownest<-as.data.frame(tnest$PX) #function bug, lowdata may larger in this case, so
  inres<-c()
  for (g in 1:dim(lownest)[1]) {
    inrese<-subset(intdata,E==lownest[g,1]&T_K==lownest[g,2]&intdata[,4]==lownest[g,3]&
                     intdata[,5]==lownest[g,4]&intdata[,6]==lownest[g,5]&
                     intdata[,7]==lownest[g,6]&intdata[,8]==lownest[g,7])[1,3]
    inres<-c(inres,as.numeric(inrese))
  }
  #Kriging model
  set.seed(sseed)
  kmodel<-MuFicokm(formula = list(~1,~1+.),MuFidesign = tnest,
                   response = list(inres,dres),nlevel = 2,
                   # covtype = "gauss",
                   # lower = list(c(t1),c(t2)),
                   covtype = "powexp",
                   formula.rho = list(~1,~1+.),
                   lower = list(c(t1,1e-10),c(t2,1e-10)),
                   # upper = list(c(10,2),c(10,2)),
                   noise.var = list(rep(n1,length(inres)),rep(n2,length(dres))),
                   control = list(trace=F)
                   #nugget.estim = T
  )
  return(list(tnest, kmodel))
}

#Input:data, tuned parameters, seed and fold number   Output: predictions on train and test set, corresponding key of data
mkrig10cv<-function(dat, indat, para, sf){
  dirm<-unique(dat[,-c(11:13)])
  set.seed(sf[1])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*sf[2]):(dim10*(sf[2]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  dirfcv2<-datr[-((1+dim10*sf[2]):(dim10*(sf[2]+1))),]
  indirfcv2<-semi_join(dat,dirfcv2)[,11:18]
  indirfcv2k<-semi_join(dat,dirfcv2)[,19]
  krigcvm<-try(prem(indirfcv2,indat,para[1],para[2],p1,p2,para[3],para[4],5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(indirfcv1)[1]);pretr<-rep(NA,dim(indirfcv2)[1])
    preteva<-rep(NA,dim(indirfcv1)[1]);pretrva<-rep(NA,dim(indirfcv2)[1])
  }else{
    pretr<-predict(krigcvm[[2]],indirfcv2[,-3],type="SK")$mean
    pretrva<-predict(krigcvm[[2]],indirfcv2[,-3],type="SK")$sig2
    prete<-predict(krigcvm[[2]],indirfcv1[,-3],type="SK")$mean
    preteva<-predict(krigcvm[[2]],indirfcv1[,-3],type="SK")$sig2
  }
  return(list(data.frame(indirfcv1[,3],prete,preteva,indirfcv1k),data.frame(indirfcv2[,3],pretr,pretrva,indirfcv2k)))
}

#Input: scale of θ, nugget, seed and fold of 10-fold CV  Output: predictions
cv10h<-function(psf){
  cv10e<-try(krig10cv(dirfs,psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("cv10h/cv10hpre6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")  #3包括parameters
  fnm2<-paste("cv10h/cv10hptr6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}

#Input: scale of θ, nugget, seed and fold of 10-fold CV  Output: predictions
cv10h8<-function(psf){
  cv10e<-try(krig10cv(dirfs,psf[1:2],psf[3:4]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("cv10h/cv10hpre8fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")  #3包括parameters
  fnm2<-paste("cv10h/cv10hptr8fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  return(cv10e)
}

cv10m6<-function(psf){
  cv10e<-try(mkrig10cv(dirfs,indirffa6[,11:18],psf[1:4],psf[5:6]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("cv10m6/cv10m6pre6fm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  fnm2<-paste("cv10m6/cv10m6ptr6fm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  gc()
  return(cv10e)
}

cv10om<-function(psf){
  cv10e<-try(mkrig10cv(dirfs,indirffa[,11:18],psf[1:4],psf[5:6]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("cv10om/cv10omprefm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  fnm2<-paste("cv10om/cv10omptrfm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  gc()
  return(cv10e)
}

cv10om8<-function(psf){
  cv10e<-try(mkrig10cv(dirfs,indirffa[,11:18],psf[1:4],psf[5:6]))
  if ('try-error' %in% class(cv10e)) {
    cv10e<-list(NA,NA)
  }
  fnm1<-paste("cv10om/cv10ompre8fm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  fnm2<-paste("cv10om/cv10omptr8fm_", psf[1], "_", psf[2], "_", psf[3], "_", psf[4], "_", psf[5], psf[6], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  gc()
  return(cv10e)
}

#For mixed data. Input: scale of θ, nugget, seed and fold of 10-fold CV  Output: predictions
cv10x<-function(psf){
  dat<-dirfs
  dirm<-unique(dat[,-c(11:13)])      #in materials space
  set.seed(psf[3])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*psf[4]):(dim10*(psf[4]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  dirfcv2<-datr[-((1+dim10*psf[4]):(dim10*(psf[4]+1))),]
  indirfcv2<-semi_join(dat,dirfcv2)[,11:18]
  indirfcv2k<-semi_join(dat,dirfcv2)[,19]
  indirfcv2<-rbind(indirfcv2, indol[,11:18])
  indirfcv2k<-c(indirfcv2k,rep(NA,4393))
  krigcvm<-try(krigm(indirfcv2,psf[1],p,rep(psf[2],dim(indirfcv2)[1]),5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(indirfcv1)[1]);pretr<-rep(NA,dim(indirfcv2)[1])
    preteva<-rep(NA,dim(indirfcv1)[1]);pretrva<-rep(NA,dim(indirfcv2)[1])
  }else{
    pretr<-predict(krigcvm,indirfcv2[,-3],type="SK")$mean
    pretrva<-predict(krigcvm,indirfcv2[,-3],type="SK")$sd
    prete<-predict(krigcvm,indirfcv1[,-3],type="SK")$mean
    preteva<-predict(krigcvm,indirfcv1[,-3],type="SK")$sd
  }
  cv10e<-list(data.frame(indirfcv1[,3],prete,preteva,indirfcv1k),data.frame(indirfcv2[,3],pretr,pretrva,indirfcv2k))
  fnm1<-paste("cv10x/cv10xpre6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("cv10x/cv10xptr6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  #return(cv10e)
}

#For mixed data kept co-located. Input: scale of θ, nugget, seed and fold of 10-fold CV  Output: predictions
cv10xa<-function(psf){
  dat<-dirfs
  dirm<-unique(dat[,-c(11:13)])      #in materials space
  set.seed(psf[3])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*psf[4]):(dim10*(psf[4]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  dirfcv2<-datr[-((1+dim10*psf[4]):(dim10*(psf[4]+1))),]
  indirfcv2<-semi_join(dat,dirfcv2)[,11:18]
  indirfcv2k<-semi_join(dat,dirfcv2)[,19]
  indirfcv2<-rbind(indirfcv2, indirfs[,11:18])
  indirfcv2k<-c(indirfcv2k,rep(NA,4721))
  krigcvm<-try(krigm(indirfcv2,psf[1],p,rep(psf[2],dim(indirfcv2)[1]),5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(indirfcv1)[1]);pretr<-rep(NA,dim(indirfcv2)[1])
    preteva<-rep(NA,dim(indirfcv1)[1]);pretrva<-rep(NA,dim(indirfcv2)[1])
  }else{
    pretr<-predict(krigcvm,indirfcv2[,-3],type="SK")$mean
    pretrva<-predict(krigcvm,indirfcv2[,-3],type="SK")$sd
    prete<-predict(krigcvm,indirfcv1[,-3],type="SK")$mean
    preteva<-predict(krigcvm,indirfcv1[,-3],type="SK")$sd
  }
  cv10e<-list(data.frame(indirfcv1[,3],prete,preteva,indirfcv1k),data.frame(indirfcv2[,3],pretr,pretrva,indirfcv2k))
  fnm1<-paste("cv10xa/cv10xpre6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  fnm2<-paste("cv10xa/cv10xptr6fm_", psf[1], "_", psf[2], "_", psf[3], psf[4], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  write.table(cv10e[[2]], fnm2, append = TRUE, sep = ",")
  #return(cv10e)
}

#For indirect data. Input: seed and fold of 10-fold CV  Output: predictions
cv10ind<-function(psf){
  dat<-dirfs
  dirm<-unique(dat[,-c(11:13)])      #in materials space
  set.seed(psf[1])
  datr<-dirm[sample(dim(dirm)[1],dim(dirm)[1]),] #random order
  dim10<-dim(datr)[1]%/%10
  dat$key<-c(1:dim(dat)[1])
  dirfcv1<-datr[(1+dim10*psf[2]):(dim10*(psf[2]+1)),]
  indirfcv1<-semi_join(dat,dirfcv1)[,11:18]
  indirfcv1k<-semi_join(dat,dirfcv1)[,19]
  prete<-predict(genm,indirfcv1[,-3],type="SK")$mean
  preteva<-predict(genm,indirfcv1[,-3],type="SK")$sd
  cv10e<-list(data.frame(indirfcv1[,3],prete,preteva,indirfcv1k))
  fnm1<-paste("cv10ind/cv10ind6fm_", psf[1], psf[2], ".csv", sep = "")
  write.table(cv10e[[1]], fnm1, append = TRUE, sep = ",")
  return(cv10e)
}

# #Input: 10-fold predictions in each fold  Output: calculated MAE and R2 for each fold
# fn.cv.calcv<-function(data){
#   cve10m<-matrix(ncol = 2)
#   for(i in 1:length(data)){
#     cve<-mean(abs(data[[i]][,2]-data[[i]][,1]))
#     r2<-1-sum((data[[i]][,2]-data[[i]][,1])^2)/
#       sum((data[[i]][,1]-mean(unlist(data[[i]][,1])))^2)
#     cve10m<-rbind(cve10m,c(cve,r2))
#   }
#   cve10m<-cve10m[-1,]
#   return(cve10m)
# }

#Input: 10-fold predictions  Output: calculated MAE and R2 for whole CV
fn.cv.calcv<-function(data){
  cve10m<-matrix(ncol = 2)
  for(i in 1:length(data)){
    cve<-mean(abs(data[[i]][,2]-data[[i]][,1]))
    r2<-1-sum((data[[i]][,2]-data[[i]][,1])^2)/
      sum((data[[i]][,1]-mean(unlist(data[[i]][,1])))^2)
    cve10m<-rbind(cve10m,c(cve,r2))
  }
  cve10m<-cve10m[-1,]
  return(cve10m)
}

#Input: calculated MAE and R2 of whole CV, parameters input   Output: best parameters
fn.cv.bp<-function(caldata, krigtune){
  krigpall<-matrix(ncol=8)
  for (i in 1:30){
    krigpr<-c(krigtune[i*50,1:2],mean(caldata[((i-1)*5+1):(i*5),1],na.rm=T),caldata[((i-1)*5+1):(i*5),1])  #1
    krigpall<-rbind(krigpall,krigpr)
  }
  krigpall<-krigpall[-1,]
  krigbp<-subset(krigpall,krigpall[,3]==min(krigpall[,3]))[1,]
  krigbp<-as.numeric(krigbp)
  return(krigbp)
}



##** Validation set matrix (varify data) **##
# Input: [i,j] of matrix, seed of test data sample and train data sample  Output: predictions on test data
matpre<-function(ijs){
  print(ijs)
  i<-ijs[1]
  j<-ijs[2]
  sseed<-ijs[3]
  k<-ijs[4]
  dirm<-unique(dirfs[,-c(11:13)])
  set.seed(sseed)
  sdirm<-dirm[sample(dim(dirm)[1],0.1*dim(dirm)[1]),]
  dirfs$key<-c(1:dim(dirfs)[1])
  vdtdata<-semi_join(dirfs,sdirm)
  dtkeep1<-anti_join(dirfs,vdtdata)
  vdtdatak<-semi_join(dirfs,vdtdata)[,19]
  set.seed(k)
  dtdata1<-dtkeep1[sample(1:dim(dtkeep1)[1],i),]
  dtdata1k<-semi_join(dirfs,dtdata1)[,19]
  intkeep2<-semi_join(indirffa[,-19],dtdata1[,-19],by=colnames(indirffa[,-19])[-13])
  intout2<-anti_join(indirffa[,-19],intkeep2)
  if(j<i){
    prete<-rep(NA,dim(vdtdata)[1]);pretr<-rep(NA,dim(dtdata1)[1])
    preteva<-rep(NA,dim(vdtdata)[1]);pretrva<-rep(NA,dim(dtdata1)[1])
  }else{
    set.seed(k)
    intdata2<-intout2[sample(1:dim(intout2)[1],(j-dim(intkeep2)[1])),]
    intdata2<-as.data.frame(rbind(intdata2,intkeep2))
    krigcvm<-try(prem(dtdata1[,11:18],intdata2[,11:18],mapara[1],mapara[2],p1,p2,mapara[3],mapara[4],5)) #1
    if ('try-error' %in% class(krigcvm)) {
      prete<-rep(NA,dim(vdtdata)[1]);pretr<-rep(NA,dim(dtdata1)[1])
      preteva<-rep(NA,dim(vdtdata)[1]);pretrva<-rep(NA,dim(dtdata1)[1])
    }else{
      pretr<-predict(krigcvm[[2]],dtdata1[,c(11,12,14:18)],type="SK")$mean
      pretrva<-predict(krigcvm[[2]],dtdata1[,c(11,12,14:18)],type="SK")$sig2
      prete<-predict(krigcvm[[2]],vdtdata[,c(11,12,14:18)],type="SK")$mean
      preteva<-predict(krigcvm[[2]],vdtdata[,c(11,12,14:18)],type="SK")$sig2
    }
  }
  prels<-list(data.frame(vdtdata[,13],prete,preteva,vdtdatak),data.frame(dtdata1[,3],pretr,pretrva,dtdata1k))
  fnm1<-paste("mat6/matpre6fm_", i, "_", j, "_", sseed, k, ".csv", sep = "")
  fnm2<-paste("mat6/matptr6fm_", i, "_", j, "_", sseed, k, ".csv", sep = "")
  write.table(prels[[1]], fnm1, append = TRUE, sep = ",")
  write.table(prels[[2]], fnm2, append = TRUE, sep = ",")
  dirfs<-dirfs[,-19]
  gc()
  return(prels)
}

matprex<-function(ijs){
  print(ijs)
  i<-ijs[1]
  j<-ijs[2]
  sseed<-ijs[3]
  k<-ijs[4]
  dirm<-unique(dirfs[,-c(11:13)])
  set.seed(sseed)
  sdirm<-dirm[sample(dim(dirm)[1],0.1*dim(dirm)[1]),]
  dirfs$key<-c(1:dim(dirfs)[1])
  vdtdata<-semi_join(dirfs,sdirm)
  dtkeep1<-anti_join(dirfs,vdtdata)
  vdtdatak<-semi_join(dirfs,vdtdata)[,19]
  set.seed(k)
  dtdata1<-dtkeep1[sample(1:dim(dtkeep1)[1],i),]
  dtdata1k<-semi_join(dirfs,dtdata1)[,19]
  if(j<i){
    intout2<-indirffa[,-19]
    set.seed(k)
    intdata2<-intout2[sample(1:dim(intout2)[1],j),]
  }else{
    intkeep2<-semi_join(indirffa[,-19],dtdata1[,-19],by=colnames(indirffa[,-19])[-13])
    intout2<-anti_join(indirffa[,-19],intkeep2)
    set.seed(k)
    intdata2<-intout2[sample(1:dim(intout2)[1],(j-dim(intkeep2)[1])),]
    intdata2<-as.data.frame(rbind(intdata2,intkeep2))
  }
  krigcvm<-try(krigm(rbind(dtdata1[,11:18], intdata2[,11:18]), 1, p, 
                     rep(1e-3,(i+j)), 5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(vdtdata)[1]);pretr<-rep(NA,dim(dtdata1)[1])
    preteva<-rep(NA,dim(vdtdata)[1]);pretrva<-rep(NA,dim(dtdata1)[1])
  }else{
    pretr<-predict(krigcvm,dtdata1[,c(11,12,14:18)],type="SK")$mean
    pretrva<-predict(krigcvm,dtdata1[,c(11,12,14:18)],type="SK")$sd
    prete<-predict(krigcvm,vdtdata[,c(11,12,14:18)],type="SK")$mean
    preteva<-predict(krigcvm,vdtdata[,c(11,12,14:18)],type="SK")$sd
  }
  prels<-list(data.frame(vdtdata[,13],prete,preteva,vdtdatak),data.frame(dtdata1[,3],pretr,pretrva,dtdata1k))
  fnm1<-paste("mat6/matprex6fm_", i, "_", j, "_", sseed, k, ".csv", sep = "")
  fnm2<-paste("mat6/matptrx6fm_", i, "_", j, "_", sseed, k, ".csv", sep = "")
  write.table(prels[[1]], fnm1, append = TRUE, sep = ",")
  write.table(prels[[2]], fnm2, append = TRUE, sep = ",")
  dirfs<-dirfs[,-19]
  gc()
  return(prels)
}

# Input: [i] of 0 row of matrix, seed of test data sample and train data sample  Output: predictions
mathpre<-function(ik){
  i<-ik[1]
  sseed<-ik[2]
  k<-ik[3]
  dirm<-unique(dirfs[,-c(11:13)])
  set.seed(sseed)
  sdirm<-dirm[sample(dim(dirm)[1],0.1*dim(dirm)[1]),]
  dirfs$key<-c(1:dim(dirfs)[1])
  vdtdata<-semi_join(dirfs,sdirm)
  dtkeep<-anti_join(dirfs,vdtdata)
  vdtdatak<-semi_join(dirfs,vdtdata)[,19]
  set.seed(k)
  dtdata<-dtkeep[sample(1:dim(dtkeep)[1],i),]
  dtdatak<-semi_join(dirfs,dtdata)[,19]
  krigcvm<-try(krigm(dtdata[,11:18],hapara[1],p,rep(hapara[2],dim(dtdata)[1]),5))
  if ('try-error' %in% class(krigcvm)) {
    prete<-rep(NA,dim(vdtdata)[1]);pretr<-rep(NA,dim(dtdata)[1])
    preteva<-rep(NA,dim(vdtdata)[1]);pretrva<-rep(NA,dim(dtdata)[1])
  }else{
    pretr<-predict(krigcvm,dtdata[,c(11,12,14:18)],type="SK")$mean
    pretrva<-predict(krigcvm,dtdata[,c(11,12,14:18)],type="SK")$sd
    prete<-predict(krigcvm,vdtdata[,c(11,12,14:18)],type="SK")$mean
    preteva<-predict(krigcvm,vdtdata[,c(11,12,14:18)],type="SK")$sd
  }
  prels<-list(data.frame(vdtdata[,13],prete,preteva,vdtdatak),data.frame(dtdata[,3],pretr,pretrva,dtdatak))
  fnm1<-paste("mat6/matpre6fm_", i, "_", sseed, k, ".csv", sep = "")
  fnm2<-paste("mat6/matptr6fm_", i, "_", sseed, k, ".csv", sep = "")
  write.table(prels[[1]], fnm1, append = TRUE, sep = ",")
  write.table(prels[[2]], fnm2, append = TRUE, sep = ",")
  dirfs<-dirfs[,-19]
  gc()
  return(prels)
}

#Input: prediction lists of matrix and parameters matrix   Output: mean MAEs for parameters
fn.mat.mae<-function(plist, pmatr){
  matem<-c()
  for(i in 1:length(plist)){
    matem<-c(matem, mean(abs(plist[[i]][,2]-plist[[i]][,1])))
  }
  matm<-matrix(ncol=3)
  for(i in 1:(length(plist)/25)){
    mmae<-mean(matem[((i-1)*25+1):(i*25)],na.rm=T)
    matm<-rbind(matm,c(pmatr[(i*25),1:2],mmae))
  }
  matm<-matm[-1,]
  return(matm)
}

#Input: prediction lists of 0 row of matrix and parameters matrix   Output: mean MAEs for parameters
fn.math.mae<-function(plist, pmatr){
  matem<-c()
  for(i in 1:length(plist)){
    matem<-c(matem, mean(abs(plist[[i]][,2]-plist[[i]][,1])))
  }
  matm<-matrix(ncol=2)
  for(i in 1:(length(plist)/25)){
    mmae<-mean(matem[((i-1)*25+1):(i*25)],na.rm=T)
    matm<-rbind(matm,c(pmatr[(i*25),1],mmae))
  }
  matm<-matm[-1,]
  return(matm)
}

#Input: seed for MuFiCokm   Output: predictions on btovss
fn.premvss<-function(ms){
  premfcokm<-prem(dirfs[,11:18], indirffa[,11:18], mapara[1], mapara[2],
                  p1, p2, mapara[3], 1e-3, ms)
  return(predict(premfcokm[[2]], btovssn[,c(11,12,14:18)], type = "SK")$mean)
}



##** Prediction and selection in virtual space **##
# change dataframe name first #
# Input: the number(/10000) of btovs   Output: number, mean and sigma2 of predictions
mprevs<-function(n){
  gc()
  prevsr<-predict(precokm[[2]], newdata = btovs1ws[((n-1)*10000+1):(n*10000), c(15,14,10,12,13,8,11)], type = "SK") #1
  #newdata的列顺序需与训练数据同
  gc()
  prevsp<-cbind(c(((n-1)*10000+1):(n*10000)), prevsr[["mean"]], prevsr[["sig2"]])
  gc()
  prevsp[,2]<-round(prevsp[,2],digits = 5); prevsp[,3]<-round(prevsp[,3],digits = 5)
  print(n)
  return(prevsp)
}

# Input: the number(/10000) of btovs   Output: number, mean and sd of predictions
hprevs<-function(n){
  gc()
  hprevsr<-predict(prekm, newdata = btovs1ws[((n-1)*10000+1):(n*10000), c(15,14,10,12,13,8,11)], type = "SK") #1
  #newdata的列顺序需与训练数据同
  gc()
  hprevsp<-cbind(c(((n-1)*10000+1):(n*10000)), hprevsr[["mean"]], hprevsr[["sd"]])
  hprevsp[,2]<-round(hprevsp[,2],digits = 5); hprevsp[,3]<-round(hprevsp[,3],digits = 5)
  gc()
  print(n)
  return(hprevsp)
}

# # Fitting function for ECs-T.  Input: data(T, ECs, ECs sd)  Output: fitting coefficients
# fitdt<-function(pdata){
#   x<-pdata$V1; y<-pdata$V2; sdl<-pdata$V3 
#   #likelihood function
#   lfun<-function(coe0, coe1, coe2, coe3, coe4){  #1
#     R = y - coe4*x^4  - coe3*x^3  - coe2*x^2 - coe1*x - coe0
#     P<-R
#     i=1
#     repeat{
#       P[i] = dnorm(R[i], 0, sdl[i], log = TRUE)  #假设误差正态分布，给定方差error，最大化残差概率
#       i = i + 1
#       if(i > length(R)) break()
#     }
#     -sum(P)
#   }
#   
#   lm.all<-mle(lfun, start = list(coe0=1e-1, coe1=-1e-4, coe2=1e-8, coe3=-1e-12, coe4=1e-16)) #1
#   # lmcoef<-lm.all@coef
#   return(lm.all)
# }
# 
# # Fitting model for ECs-T.  Input: data(T, ECs, ECs sd)  Output: kriging predictions
# fitdt<-function(pdata){
#   gc()
#   x<-pdata$V1; y<-pdata$V2; sdl<-pdata$V3
#   dtkm<-km(formula = ~1,design = as.data.frame(x),
#             response = y,covtype = "powexp",
#             control = list(trace=F),
#             lower = c(t,1e-10),
#             nugget.estim = T)
#   dtskm<-km(formula = ~1,design = as.data.frame(x),
#            response = sdl,covtype = "powexp",
#            control = list(trace=F),
#            lower = c(t,1e-10),
#            nugget.estim = T)
#   kmp<-predict(dtkm,data.frame(x=c(233:393)),type="SK")$mean
#   kmps<-predict(dtskm,data.frame(x=c(233:393)),type="SK")$mean
#   kmt<-data.frame(V1=c(233:393),V2=kmp,V3=kmps)
#   return(kmt)
# }
# 
# # Input: the number of btovs0m   Output: number, mean and sd of RT ECs and temp width
# mmoprevs<-function(n){
#   gc()
#   mprevsmn<-mprevsall[n,]
#   for(i in 1:8){
#     mprevsmn<-rbind(mprevsmn,mprevsall[134484*i+n,])
#   }
#   mprevsmn<-cbind(V1=c(233,253,273,293,313,333,353,373,393), mprevsmn)
#   mprevsmn$V3<-sqrt(mprevsmn$V3); mprevsmn<-as.data.frame(mprevsmn)
#   ttt<-fitdt(mprevsmn)
#   org<-range(ttt[which((ttt$V2+0.1*ttt$V3)>(max(ttt$V2)*0.8)),1])
#   irg<-range(ttt[which((ttt$V2-0.1*ttt$V3)>(max(ttt$V2)*0.8)),1])
#   mrg<-c(mean(c(org[1],irg[1])),mean(c(org[2],irg[2])))
#   twid<-mrg[2]-mrg[1]
#   twids<-(org[2]-org[1]-irg[2]+irg[1])/2
#   return(c(as.numeric(mprevsmn[4,c(2,3)]),twid,twids,mrg))
# }
# 
# # Input: the number of btovs0m   Output: number, mean and sd of RT ECs and temp width
# hmoprevs<-function(n){
#   gc()
#   hprevsmn<-hprevsall[n,]
#   for(i in 1:8){
#     hprevsmn<-rbind(hprevsmn,hprevsall[134484*i+n,])
#   }
#   hprevsmn<-cbind(V1=c(233,253,273,293,313,333,353,373,393), hprevsmn)
#   ttt<-fitdt(hprevsmn)
#   org<-range(ttt[which((ttt$V2+0.1*ttt$V3)>(max(ttt$V2)*0.8)),1])
#   irg<-range(ttt[which((ttt$V2-0.1*ttt$V3)>(max(ttt$V2)*0.8)),1])
#   mrg<-c(mean(c(org[1],irg[1])),mean(c(org[2],irg[2])))
#   twid<-mrg[2]-mrg[1]
#   twids<-(org[2]-org[1]-irg[2]+irg[1])/2
#   return(c(as.numeric(hprevsmn[4,c(2,3)]),twid,twids,mrg))
# }

#温域初筛
# Input: the number of btovs1m   Output: selected number
mprews<-function(n){
  gc()
  mprevsws<-c()
  for(i in 0:5){
    mprevsws<-c(mprevsws,mprevsss[702567*i+n,2])    #1 迭代修改
  }
  wsc<-which(mprevsws>0.8*max(mprevsws))
  if(length(wsc)>1){           
    return(n)
  }
}

# Input: the number of btovs0m   Output: selected number
hprews<-function(n){
  gc()
  hprevsws<-c()
  for(i in 0:5){
    hprevsws<-c(hprevsws,hprevsss[702567*i+n,2])   #1 迭代修改
  }
  wsc<-which(hprevsws>0.8*max(hprevsws))
  if(length(wsc)>3){            #1 原本为两个温度点>0.8(length>1),尝试改为多个温度点>0.8(length>3)
    return(n)
  }
}

#温域计算
#Input: the number of mprevsws   Output: -70℃ECs, mean and sd of temp width, corresponding temps
mmoprevs<-function(n){
  mprevsmn<-mprevsws[n,]
  for(i in 1:40){
    mprevsmn<-rbind(mprevsmn,mprevsws[12727*i+n,])
  }
  mprevsmn<-cbind(V1=c(123,128,133,138,143,148,153,158,163,168,173,178,183,188,
                       193,198,203,208,213,218,223,228,233,238,243,248,253,258,
                       263,268,273,278,283,288,293,298,303,308,313,318,323), mprevsmn)
  mprevsmn$V3<-sqrt(mprevsmn$V3); mprevsmn<-as.data.frame(mprevsmn)
  #用大于0.8max个数推算温域
  mtw<-mprevsmn[which(mprevsmn$V2>(max(mprevsmn$V2)*0.8)),1]
  mwid<-length(mtw)*5
  owid<-length(which((mprevsmn$V2+0.05*mprevsmn$V3)>(max(mprevsmn$V2)*0.8)))*5
  iwid<-length(which((mprevsmn$V2-0.05*mprevsmn$V3)>(max(mprevsmn$V2)*0.8)))*5
  twids<-(owid-iwid)/2
  return(c(as.numeric(mprevsmn[15,c(2,3)]),mwid,twids,mtw))
}

#Input: the number of hprevsws   Output: -70℃ECs, mean and sd of temp width, corresponding temps
hmoprevs<-function(n){
  hprevsmn<-hprevsws[n,]
  for(i in 1:40){
    hprevsmn<-rbind(hprevsmn,hprevsws[12727*i+n,])
  }
  hprevsmn<-cbind(V1=c(123,128,133,138,143,148,153,158,163,168,173,178,183,188,
                       193,198,203,208,213,218,223,228,233,238,243,248,253,258,
                       263,268,273,278,283,288,293,298,303,308,313,318,323), hprevsmn)
  hprevsmn$V3<-sqrt(hprevsmn$V3); hprevsmn<-as.data.frame(hprevsmn)
  #用大于0.8max个数推算温域
  mtw<-hprevsmn[which(hprevsmn$V2>(max(hprevsmn$V2)*0.8)),1]
  mwid<-length(mtw)*5
  owid<-length(which((hprevsmn$V2+0.05*hprevsmn$V3)>(max(hprevsmn$V2)*0.8)))*5
  iwid<-length(which((hprevsmn$V2-0.05*hprevsmn$V3)>(max(hprevsmn$V2)*0.8)))*5
  twids<-(owid-iwid)/2
  return(c(as.numeric(hprevsmn[15,c(2,3)]),mwid,twids,mtw))
}


#*********#
#Calculate the configurational entropy
#Input: dataframe with 1~10 columns of elements   Output: a vector of calculated entropy corresponding to each row of the dataframe
confentropy<-function(df){
  csm<-matrix(nrow=dim(df)[1],ncol = 10)
  for(i in 1:10){
    csm[,i]<-round(df[,i]*log(df[,i]),3)
  }
  confe<-apply(csm,1,sum,na.rm=T)
  return(confe)
}
#*********#


#* fake AL *#
#Input: index of dataset   Output: index of dataset, select row of dirfav & dirm
fAL<-function(li){
  trdat<-dirfatl[[li]]; tedat<-dirfavl[[li]]
  prekm<-krigm(trdat[,11:18], hapara[1], p, hapara[2], 567)
  hprev<-predict(prekm, newdata = tedat[, c(11,12,14:18)], type = "SK")
  fnm<-paste("fALh/dirfavpre_", it, "_", li, ".csv", sep = "")
  write.table(data.frame(tedat[,13],hprev[["mean"]],hprev[["sd"]]), fnm, append = TRUE, sep = ",")
  ze<-(hprev[["mean"]]-max(hprev[["mean"]]))/hprev[["sd"]]
  ego<-hprev[["sd"]]*(dnorm(ze)+ze*pnorm(ze))
  sele<-order(ego,decreasing = T)[1]
  selected_material <- tedat[sele, -c(11:13)]

  # 使用数值比较来找到dirm中的实际索引
  selected_vec <- as.numeric(selected_material)
  matches <- apply(dirm, 1, function(x) all(abs(as.numeric(x) - selected_vec) < 1e-10))
  row_numbers <- which(matches)[1]
  cat("Final result: li =", li, ", sele =", sele, ", row_numbers =", row_numbers, "\n")
  
  return(c(li,sele,row_numbers))
}

#Input: index of dataset   Output: index of dataset, select row of dirfav & dirm
fALm<-function(li){
  trdat<-dirfmatl[[li]]; tedat<-dirfmavl[[li]]
  precokm<-prem(trdat[,11:18], indirffa[,11:18], 1e-4, 1e-10,
                                p1, p2, 1e-10, 1e-3, 5)
  mprev<-predict(precokm[[2]], newdata = tedat[, c(11,12,14:18)], type = "SK")
  fnm<-paste("fALh/dirfmavpre_", it, "_", li, ".csv", sep = "")
  write.table(data.frame(tedat[,13],mprev[["mean"]],mprev[["sig2"]]), fnm, append = TRUE, sep = ",")
  ze<-(mprev[["mean"]]-max(mprev[["mean"]]))/sqrt(mprev[["sig2"]])
  ego<-sqrt(mprev[["sig2"]])*(dnorm(ze)+ze*pnorm(ze))
  sele<-order(ego,decreasing = T)[1]
  selected_material <- tedat[sele, -c(11:13)]
  
  # 使用数值比较来找到dirm中的实际索引
  selected_vec <- as.numeric(selected_material)
  matches <- apply(dirm, 1, function(x) all(abs(as.numeric(x) - selected_vec) < 1e-10))
  row_numbers <- which(matches)[1]
  cat("Final result: li =", li, ", sele =", sele, ", row_numbers =", row_numbers, "\n")
  
  return(c(li,sele,row_numbers))
}

#Input: the index of dirm,  Output: t-SNE plot with corresponding location
davtsnei<-function(index){
  matches <- apply(dirfav13[,-c(11:13)], 1, function(x) all(abs(as.numeric(x) - dirm[index,]) < 1e-8))
  # 第二张图应用相同的坐标范围
  ggplot(data.frame(x=davtsne$Y[matches,1],y=davtsne$Y[matches,2]),
         aes(x = x, y = y)) +
    geom_point(size = 3, color="black") +
    scale_x_continuous(name = "tSNE_1") +
    scale_y_continuous(name = "tSNE_2") +
    theme_bw(base_size = 27) +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
          axis.title = element_text(face = "bold", family = "serif"),
          axis.ticks.length = unit(-0.25, "cm"),
          legend.position = element_blank(),
          plot.margin = unit(c(0, 0.5, 0, 0), "cm"))+
    #coord_cartesian(xlim = c(-40,30), ylim = c(-40,30))
    coord_cartesian(xlim = c(-28,-17), ylim = c(13,21))
}

#Input: the index of dirm,  Output: t-SNE plot with corresponding best location
dinatsnei<-function(index){
  matches <- apply(dirfav13[,-c(11:13)], 1, function(x) all(abs(as.numeric(x) - dirm[index,]) < 1e-8))
  match1<-which(dirfav13[,13]==max(dirfav13[matches,13]))
  # 第二张图应用相同的坐标范围
  ggplot(data.frame(x=dinatsne$Y[match1+length(indout[,1])+length(davout[,1]),1],
                    y=dinatsne$Y[match1+length(indout[,1])+length(davout[,1]),2]),
         aes(x = x, y = y)) +
    geom_point(size = 3, color="black") +
    scale_x_continuous(name = "t-SNE 1", limits = c(-61,55)) +
    scale_y_continuous(name = "t-SNE 2", limits = c(-58,60)) +
    theme_bw(base_size = 27) +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_blank(),  # 移除默认边框
          axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
          axis.text = element_text(color = "black", size = 23, family = "sans"),
          axis.ticks.length = unit(-0.25, "cm"),
          # axis.text = element_blank(),
          axis.title = element_text(family = "sans"),
          # axis.ticks.length = unit(0, "cm"),
          legend.position = element_blank(),
          plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
}

#获取迭代点t-SNE坐标
#Input: the index of dirm,  Output: t-SNE coordinate
dinatsnec<-function(index){
  matches <- apply(dirfav13[,-c(11:13)], 1, function(x) all(abs(as.numeric(x) - dirm[index,]) < 1e-8))
  match1<-which(dirfav13[,13]==max(dirfav13[matches,13]))
  match1p<-match1+length(indout[,1])+length(davout[,1])
  return(data.frame(x=dinatsne$Y[match1p,1],y=dinatsne$Y[match1p,2]))
  }

#计算New中每个点到Indirect各点的最短距离
#Input: t-SNE坐标矩阵，目标点行数，参照点行数     Output: New各点与Indirect最短距离数值向量
calculate_min_distance <- function(data_matrix, targ_range, ref_range) {
  target_points <- data_matrix[targ_range, ]
  reference_points <- data_matrix[ref_range, ]
  
  min_distances <- apply(target_points, 1, function(target) {
    distances <- sqrt((reference_points[, 1] - target[1])^2 + 
                        (reference_points[, 2] - target[2])^2)
    return(min(distances))
  })
  
  return(min_distances)
}

#读入预测文件，由于append=T，部分文件写了多组运行数据，只读入最后一组正确数据
read_correct_data <- function(fnm) {
  # 读取文件为文本
  txt <- readLines(fnm, warn = FALSE)
  # 找到表头所在的行，假设表头是由特殊的列名标识
  hd <- grep('^"tedat\\.\\.\\.13\\."[,;]', txt)
  #hd <- grep('^"tedat\\.\\.\\.13\\.","hprev\\.\\.\\.mean\\.\\.\\.","hprev\\.\\.\\.sd\\.\\.\\."$', txt)
  # 只保留从最后一个表头开始的内容
  txt_new <- txt[hd[length(hd)] : length(txt)]
  # 写入临时文件，避免改变原始文件
  temp_file <- tempfile(fileext = ".csv")
  writeLines(txt_new, temp_file, useBytes = TRUE)
  # 读取修正后的数据部分
  return(read.csv(temp_file))
}

#对UQ效果进行评估
#Input: data frame and colnames  Output: Coverage(真实值落在μ±1σ、μ±2σ 的比例), mean and sd of z score
uq_metrics <- function(df, y_col = "tedat...13.", mu_col, sig_col) {
  y  <- df[[y_col]]
  mu <- df[[mu_col]]
  sg <- df[[sig_col]]
  
  # 覆盖率：mu ± k*sigma
  cov_k <- function(k) mean(y >= (mu - k*sg) & y <= (mu + k*sg))
  cov68 <- cov_k(1)   # 理论约0.6827
  cov95 <- cov_k(2)   # 理论约0.9545
  cov99 <- cov_k(3)   # 理论约0.9973
  
  # 标准化残差
  z <- (y - mu) / sg
  z_mean <- mean(z)
  z_sd   <- sd(z)
  
  return(data.frame(
    n = length(y),
    cov68 = cov68, cov95 = cov95, cov99 = cov99,
    z_mean = z_mean, z_sd = z_sd
  ))
}

# ==============================
# 行匹配函数：把高精度设计点在低精度设计点中的位置找出来
# 适用于嵌套设计 D_H subset D_L
# ==============================
match_rows <- function(A, B, digits = 12) {
  keyA <- apply(round(as.matrix(A), digits), 1, paste, collapse = "_")
  keyB <- apply(round(as.matrix(B), digits), 1, paste, collapse = "_")
  idx <- match(keyA, keyB)
  if (any(is.na(idx))) {
    stop("有高精度设计点未能在低精度设计点中匹配到，请检查设计点是否严格嵌套。")
  }
  idx
}

# ==============================
# 把矩阵转为 ggplot 热图数据框
# ==============================
mat_to_df <- function(M, ord = NULL) {
  if (!is.null(ord)) M <- M[ord, ord, drop = FALSE]
  df <- as.data.frame(as.table(M))
  colnames(df) <- c("i", "j", "value")
  df$i <- as.integer(df$i)
  df$j <- as.integer(df$j)
  df
}

# ==============================
# 从 MuFicokriging 两层模型中提取：
# 1) 高精度共同设计点上的低精度协方差
# 2) 缩放后的低精度继承项 rho^2 * C_L
# 3) 高精度层残差校正协方差 C_delta
# ==============================
extract_cov_components_2level <- function(fit) {
  # level-1: low fidelity model
  kmL <- fit$cok[[1]]
  # level-2: discrepancy / corrected high-fidelity recursive model
  kmD <- fit$cok[[2]]
  
  # 设计点
  XL <- as.matrix(kmL@X)  # low-fidelity design
  XH <- as.matrix(kmD@X)  # high-fidelity design
  
  # 找到高精度点在低精度设计中的位置
  idx_H_in_L <- match_rows(XH, XL)
  
  # 低精度训练协方差矩阵（在 D_L 上）
  CL_train <- crossprod(kmL@T)
  
  # 限制到高精度共同设计点 D_H 上
  CL_on_H <- CL_train[idx_H_in_L, idx_H_in_L, drop = FALSE]
  
  # 残差校正项训练协方差矩阵（本来就在 D_H 上）
  Cdelta <- crossprod(kmD@T)
  
  # rho
  rho <- as.numeric(summary(fit)$Rho.Val[[1]])
  
  # 低精度对高精度协方差的继承项：rho^2 * C_L
  CL_scaled <- (rho^2) * CL_on_H
  
  list(
    XL = XL,
    XH = XH,
    idx_H_in_L = idx_H_in_L,
    rho = rho,
    CL_on_H = CL_on_H,
    CL_scaled = CL_scaled,
    Cdelta = Cdelta
  )
}

# ==============================
# 生成统一排序（让两张热图可直接比较）
# 默认按低精度继承项的相关矩阵聚类排序
# ==============================
make_common_order <- function(Cref) {
  Rref <- cov2cor(Cref)
  d <- as.dist(1 - Rref)
  hclust(d, method = "average")$order
}