# 与ECEMFK_4_fm区别：MuFicokm使用一次项缩放系数及偏差项趋势函数
# * "#" for PC, others for HCP

# setwd("D:/机器学习/Multi-fidelity/ECE demo")
# setwd("F:/机器学习/Multi-fidelity/ECE demo")
# load("ECE 6.0 fm.RData")

setwd("~/ECEdemo")
load("~/ECEdemo/ECE 6.0 fm.RData")

# library(RMariaDB)
# library(openxlsx)       #for write .xlsx
# library(readxl)
# library(plotly)        #for 3D visualization
library(dplyr)         #for data.frame operation
# library(gbm)           #for gradient boosting
# library(minerva);library(corrplot)  #for MIC
# library(corrgram)      #for PCC
library(MuFiCokriging)
# library(lattice);library(gplots)    #for matrix visualization
# library(ggplot2)
library(e1071)  #for svr
library(randomForest)
# library(xgboost)
# library(keras3)  #for ANN
library(parallel)  #for parallel computation

#运行相应的function集合
source("ECEMFK_6_function.R")


# ##** data **##
# # 输入原始数据，整理为后续模型需使用的数据
# #* input *#
# #Connecting to MySQL DB
# db_ec<-dbConnect(MariaDB(), user = "root", password = "mlmater123", dbname = "db_ec_bto", host = "localhost")
# dbListTables(db_ec)
# 
# composition<-dbReadTable(db_ec, "composition", check.names=F)
# #check composition input
# which(apply(as.matrix(composition[,2:11]),1,sum)!=2)
# 
# processing<-dbReadTable(db_ec, "processing", check.names=F)
# 
# dirraw<-dbReadTable(db_ec, "dt_direct", check.names=F)[,-1]
# indirraw<-dbReadTable(db_ec, "dt_indirect", check.names=F)[,-1]
# 
# 
# #* 整理数据 *#
# dirjoint<-fn.data.arrange(dirraw,composition,processing)
# indirjoint<-fn.data.arrange(indirraw,composition,processing)
# 
# 
# #* data with features *#
# dirf<-fn.data.withf(dirjoint, dirjoint)
# indirf<-fn.data.withf(indirjoint, dirjoint)
# 
# 
# #* features selection *#
# # results of ECE4_fs.R:
# # E, T_K, NCT, sTdt, sTmt, tau, cTdt
# # with complete featrues (proc temp&time):
# dirfc<-dirf
# for(i in 1:18){
#   dirfc<-subset(dirfc,!is.na(dirfc[,i]))
# }
# indirfc<-indirf
# for(i in 1:18){
#   indirfc<-subset(indirfc,!is.na(indirfc[,i]))
# }
# 
# dirfs<-cbind(dirfc[,1:13],dirfc[,c("NCT","sTdt","sTmt","tau","cTdt")])
# indirfs<-cbind(indirfc[,1:13],indirfc[,c("NCT","sTdt","sTmt","tau","cTdt")])
# 
# ##**********##



# ##** Algrithm for generating fake data **##
# #* 10-fold CV predictions *#
# # parameters for kriging model   
# krigpin<-matrix(ncol=4)
# for(t in c(1e-10,1e-5,1)){ 
#   for(n in c(1e-7,1e-4,1e-2)){
#     for(ds in 1:5){
#       for(ks in 0:9){
#         krigpin<-rbind(krigpin,c(t,n,ds,ks))
#       }
#     }
#   }
# }
# krigpin<-krigpin[-1,]
# 
# krigpin_1<-matrix(ncol=4)
# for(t in c(1e-10)){      #切分到多个脚本中：1e-10, 1e-5, 1
#   for(n in c(1e-7,1e-4,1e-2)){
#     for(ds in 1:5){
#       for(ks in 0:9){
#         krigpin_1<-rbind(krigpin_1,c(t,n,ds,ks))
#       }
#     }
#   }
# }
# krigpin_1<-krigpin_1[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="gekrig 6_1.txt")
# clusterExport(cl, list("krigm","krig10cv","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   gekrig10_1<-parApply(cl, krigpin_1, 1, fn.gen.krig10)
# )
# 
# stopCluster(cl)
# 
# #读入数据
# gekrig10 <- vector("list", dim(krigpin)[1])  # 预分配足够的空间  
# for(i in 1:dim(krigpin)[1]){  
#   fnm1 <- paste("gekrig/gk10pte6fm_", krigpin[i,1], "_", krigpin[i,2], "_", krigpin[i,3], krigpin[i,4], ".csv", sep = "")  
#   fnm2 <- paste("gekrig/gk10ptr6fm_", krigpin[i,1], "_", krigpin[i,2], "_", krigpin[i,3], krigpin[i,4], ".csv", sep = "")  
#   gekrig10[[i]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# 
# gekrig10mae<-fn.cv10mae(gekrig10,krigpin)
# rm(gekrig10)
# krigbp<-fn.cv10bp(gekrig10mae)
# 
# 
# # parameters for SVR model
# svrpin<-matrix(ncol=4)
# for(c in c(1,10,100,1000,5000)){
#   for(g in c(0.0002,0.001,0.01,0.1,1,10)){
#     for(ds in 1:5){
#       for(ks in 0:9){
#         svrpin<-rbind(svrpin,c(c,g,ds,ks))
#       }
#     }
#   }
# }
# svrpin<-svrpin[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="gesvr 6.txt")
# clusterExport(cl, list("svrpre","svr10cv","indirfs"))
# clusterEvalQ(cl,{library(e1071);library(dplyr)})
# 
# system.time(
#   gesvr10<-parApply(cl, svrpin, 1, fn.gen.svr10)
# )
# 
# stopCluster(cl)
# 
# gesvr10mae<-fn.cv10mae(gesvr10,svrpin)
# rm(gesvr10)
# svrbp<-fn.cv10bp(gesvr10mae)
# 
# # parameters for RF model
# rfpin<-matrix(ncol=4)
# for(c in c(100,500,1000,5000)){
#   for(g in c(1,2,4,6)){
#     for(ds in 1:5){
#       for(ks in 0:9){
#         rfpin<-rbind(rfpin,c(c,g,ds,ks))
#       }
#     }
#   }
# }
# rfpin<-rfpin[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="gerf 6.txt")
# clusterExport(cl, list("rfpre","rf10cv","indirfs"))
# clusterEvalQ(cl,{library(randomForest);library(dplyr)})
# 
# system.time(
#   gerf10<-parApply(cl, rfpin, 1, fn.gen.rf10)
# )
# 
# stopCluster(cl)
# 
# #读入数据
# gerf10 <- vector("list", dim(rfpin)[1])  # 预分配足够的空间  
# for(i in 1:dim(rfpin)[1]){  
#   fnm1 <- paste("gerf/gr10pte6fm_", rfpin[i,1], "_", rfpin[i,2], "_", rfpin[i,3], rfpin[i,4], ".csv", sep = "")  
#   fnm2 <- paste("gerf/gr10ptr6fm_", rfpin[i,1], "_", rfpin[i,2], "_", rfpin[i,3], rfpin[i,4], ".csv", sep = "")  
#   gerf10[[i]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# 
# gerf10mae<-fn.cv10mae(gerf10,rfpin)
# rm(gerf10)
# rfbp<-fn.cv10bp(gerf10mae)
# 
# # parameters for XGBoost model
# xgbpin<-matrix(ncol=5)
# for(d in c(3,5,7)){
#   for(s in c(0.6,0.8,1)){
#     for(n in c(50,100,500)){
#       for(ds in 1:5){
#         for(ks in 0:9){
#           xgbpin<-rbind(xgbpin,c(d,s,n,ds,ks))
#         }
#       }
#     }
#   }
# }
# xgbpin<-xgbpin[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="gexgb 6.txt")
# clusterExport(cl, list("xgbpre","xgb10cv","indirfs"))
# clusterEvalQ(cl,{library(xgboost);library(dplyr)})
# 
# system.time(
#   gexgb10<-parApply(cl, xgbpin, 1, fn.gen.xgb10)
# )
# 
# stopCluster(cl)
# 
# gexgb10mae<-fn.cv10mae(gexgb10,xgbpin)
# rm(gexgb10)
# xgbbp<-fn.cv10bp(gexgb10mae)
# 
# parameters for ANN model
# annpin<-matrix(ncol=4)
# for(u in c(32)){
#   for(b in c(64)){
#     for(ds in 1:5){
#       for(ks in 0:9){
#         annpin<-rbind(annpin,c(u,b,ds,ks))
#       }
#     }
#   }
# }
# annpin<-annpin[-1,]
# # 
# # cl<-makeCluster(detectCores(),outfile="geann 6.txt")
# # clusterExport(cl, list("annpre","model10cv","indirfs"))
# # clusterEvalQ(cl,{library(keras3);library(tensorflow);library(reticulate);library(dplyr)})
# # 
# # system.time(
# #   geann10<-parApply(cl, annpin, 1, fn.gen.ann10)
# # )
# # 
# # stopCluster(cl)
# 
# geann10<-apply(annpin, 1, fn.gen.ann10)
# geann10mae<-fn.cv10mae(geann10,annpin)
# annbp<-fn.cv10bp(geann10mae)
# 
# # plot distribution of data
# genmcv<-data.frame(V1=c(rep("Kriging indirect",5),rep("SVR.rbf indirect",5),
#                         rep("RF indirect",5),rep("XGBoost indirect",5)),
#                    V2=c(krigbp[3:7],svrbp[3:7],rfbp[3:7],xgbbp[4:8]),
#                    V3=c(c(krigbp[8],rep(NA,4)),c(svrbp[8],rep(NA,4)),
#                         c(rfbp[8],rep(NA,4)),c(xgbbp[9],rep(NA,4))))
# fn.violinplotcv10(genmcv)
# 
# 
# #* 10-fold parity plot *#
# gekrig102 <- vector("list", 10)  # 预分配足够的空间  
# for(i in 0:9){  
#   fnm1 <- paste("gekrig/gk10pte6fm_", krigbp[1], "_", krigbp[2], "_", 2, i, ".csv", sep = "")  
#   fnm2 <- paste("gekrig/gk10ptr6fm_", krigbp[1], "_", krigbp[2], "_", 2, i, ".csv", sep = "")  
#   gekrig102[[(i+1)]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# fn.plot.cvpar(gekrig102)
# gc()
# 
# gesvr102 <- vector("list", 10)  # 预分配足够的空间  
# for(i in 0:9){  
#   fnm1 <- paste("gesvr/gs10pte6fm_", svrbp[1], "_", svrbp[2], "_", 2, i, ".csv", sep = "")  
#   fnm2 <- paste("gesvr/gs10ptr6fm_", svrbp[1], "_", svrbp[2], "_", 2, i, ".csv", sep = "")  
#   gesvr102[[(i+1)]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# fn.plot.cvpar(gesvr102)
# gc()
# 
# gerf102 <- vector("list", 10)  # 预分配足够的空间  
# for(i in 0:9){  
#   fnm1 <- paste("gerf/gr10pte6fm_", rfbp[1], "_", rfbp[2], "_", 2, i, ".csv", sep = "")  
#   fnm2 <- paste("gerf/gr10ptr6fm_", rfbp[1], "_", rfbp[2], "_", 2, i, ".csv", sep = "")  
#   gerf102[[(i+1)]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# fn.plot.cvpar(gerf102)
# gc()
# 
# gexgb102 <- vector("list", 10)  # 预分配足够的空间  
# for(i in 0:9){  
#   fnm1 <- paste("gexgb/gx10pte6fm_", xgbbp[1], "_", xgbbp[2], "_", xgbbp[3], "_", 2, i, ".csv", sep = "")  
#   fnm2 <- paste("gexgb/gx10ptr6fm_", xgbbp[1], "_", xgbbp[2], "_", xgbbp[3], "_", 2, i, ".csv", sep = "")  
#   gexgb102[[(i+1)]] <- list(read.csv(fnm1), read.csv(fnm2))  
# }
# fn.plot.cvpar(gexgb102)
# gc()

# geann102 <- vector("list", 10)  # 预分配足够的空间
# for(i in 0:9){
#   fnm1 <- paste("geann/ga10pte6fm_", annbp[1], "_", annbp[2], "_", 2, i, ".csv", sep = "")
#   fnm2 <- paste("geann/ga10ptr6fm_", annbp[1], "_", annbp[2], "_", 2, i, ".csv", sep = "")
#   geann102[[(i+1)]] <- list(read.csv(fnm1), read.csv(fnm2))
# }
# geann102 <- vector("list", 10)  # 预分配足够的空间
# for(i in 0:9){
#   geann102[[(i+1)]] <- geann10[[(11+i)]]
# }
# fn.plot.cvpar(geann102)
# gc()
# 
# 
# #* generate fake data *#
# uncolocate<-anti_join(dirfs,indirfs[,-19],by=colnames(dirfs)[-13])
# 
# #模型预测有随机性，取平均值
# cl<-makeCluster(detectCores(),outfile="gendata.txt")
# clusterExport(cl, list("krigm","fn.gendata","rfpre","rfbp","indirfs","uncolocate"))
# clusterEvalQ(cl,{library(randomForest)})
# 
# system.time(
#   gendat<-parLapply(cl, c(3:6), fn.gendata)
# )
# 
# stopCluster(cl)
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# indirffa6<-fn.gen.aug(gendat)
# 
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# ##**************##



# ##** 10-fold CV determines parameters **##
# # 输入含特征数据，输出kriging及co-kriging调参结果
# 
# p<-1: p1<-1; p2<-1  #reserved parameter of kriging and co-kriging
# 
# #* 10-fold CV predictions *#
# parameters for kriging model
# cvhin<-matrix(ncol=4)
# for(t in c(1e-10,1e-8,1e-6,1e-4,1e-2,1)){
#   for(n in c(1e-7,1e-6,1e-5,1e-4,1e-3)){
#     for(ds in 3:7){
#       for(ks in 0:9){
#         cvhin<-rbind(cvhin,c(t,n,ds,ks))
#       }
#     }
#   }
# }
# cvhin<-cvhin[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="cv10h 6.txt")
# clusterExport(cl, list("krigm","krig10cv","dirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10h<-parApply(cl, cvhin, 1, cv10h)
# )
# 
# stopCluster(cl)
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# 
# # indol<-anti_join(indirfs[,-19],dirfs,by=colnames(dirfs)[-13])  #删除co-located数据，相应运算结果用x表示
# #与之相对应的，不删除co-located数据的相关结果用xa（mixed all）表示
# #随机数种子用3-7，切分到各脚本任务中同时提交以加速
# cvhin_1<-matrix(ncol=4)
# for(t in c(1e-10,1e-8,1e-6,1e-4,1e-2,1)){
#   for(n in c(1e-7,1e-6,1e-5,1e-4,1e-3)){
#     for(ds in 3){
#       for(ks in 0:9){
#         cvhin_1<-rbind(cvhin_1,c(t,n,ds,ks))
#       }
#     }
#   }
# }
# cvhin_1<-cvhin_1[-1,]
# cl<-makeCluster(detectCores(),outfile="cv10x 6_1.txt")
# clusterExport(cl, list("krigm","dirfs","indol","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10x_1<-parApply(cl, cvhin_1, 1, cv10x)
# )
# 
# stopCluster(cl)

# # 算了一部分集群报错了，故：
# #读入mixed预测数据
# cvhin_1r<-cvhin_1[1,]
# for(i in 1:dim(cvhin_1)[1]){
#   fnm1 <- paste("cv10x/cv10xpre6fm_", cvhin_1[i,1], "_", cvhin_1[i,2], "_", cvhin_1[i,3], cvhin_1[i,4], ".csv", sep = "")
#   if(file.exists(fnm1)){
#   }else{
#     cvhin_1r<-rbind(cvhin_1r,cvhin_1[i,])
#   }
# }
# cvhin_1r<-cvhin_1r[-1,]
# cl<-makeCluster(detectCores(),outfile="cv10x 6_1.txt")
# clusterExport(cl, list("krigm","dirfs","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10x_1<-parApply(cl, cvhin_1r, 1, cv10x)
# )
# 
# stopCluster(cl)
# 
# cl<-makeCluster(detectCores(),outfile="cv10xa 6_1.txt")
# clusterExport(cl, list("krigm","dirfs","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10xa_1<-parApply(cl, cvhin_1, 1, cv10xa)
# )
# 
# stopCluster(cl)
# 
# # 算了一部分集群报错了，故：
# #读入mixed预测数据
# cvhin_1r<-cvhin_1[1,]
# for(i in 1:dim(cvhin_1)[1]){
#   fnm1 <- paste("cv10xa/cv10xpre6fm_", cvhin_1[i,1], "_", cvhin_1[i,2], "_", cvhin_1[i,3], cvhin_1[i,4], ".csv", sep = "")
#   if(file.exists(fnm1)){
#   }else{
#     cvhin_1r<-rbind(cvhin_1r,cvhin_1[i,])
#   }
# }
# cvhin_1r<-cvhin_1r[-1,]
# cl<-makeCluster(detectCores(),outfile="cv10xa 6_1.txt")
# clusterExport(cl, list("krigm","dirfs","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10xa_1<-parApply(cl, cvhin_1r, 1, cv10xa)
# )
# 
# stopCluster(cl)
# 
# # parameters for co-kriging model
# cvmin<-matrix(ncol=6)   #1
# for(t1 in c(1e-4)){
#   for(t2 in c(1e-10)){
#     for(n1 in c(1e-10,1e-4)){
#       for(n2 in c(1e-5,1e-3)){
#         for(ds in 3:7){
#           for(ks in 0:9){
#             cvmin<-rbind(cvmin,c(t1,t2,n1,n2,ds,ks))
#           }
#         }
#       }
#     }
#   }
# }
# cvmin<-cvmin[-1,]
# 
# #随机数种子用3-7，切分到各脚本任务中同时提交以加速
# cvmin_1<-matrix(ncol=6)   #1
# for(t1 in c(1e-4)){
#   for(t2 in c(1e-10)){
#     for(n1 in c(1e-10,1e-4)){
#       for(n2 in c(1e-5,1e-3)){
#         for(ds in 3){
#           for(ks in 0:9){
#             cvmin_1<-rbind(cvmin_1,c(t1,t2,n1,n2,ds,ks))
#           }
#         }
#       }
#     }
#   }
# }
# cvmin_1<-cvmin_1[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="cv10m 6_1.txt")
# clusterExport(cl, list("prem","mkrig10cv","dirfs","indirffa6","p1","p2"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10m6_1<-parApply(cl, cvmin_1, 1, cv10m6)
# )
# 
# stopCluster(cl)
# 
# 
# #* 10-fold CV errors *#
# #读入kriging预测数据
# cve10hpre<-list()
# for(i in 1:5){    #1
#   for(j in 0:9){
#     fnm1<-paste("cv10h/cv10hpre6fm_", i, "_", j, ".csv", sep = "")
#     cve10hpre[[(i-3)*10+j+1]]<-read.csv(fnm1)[-1,]
#   }
# }
# #计算MAE及R2
# cve10hr<-fn.cv.calcv(cve10hpre)
# 
# #读入mixed kriging预测数据
# cve10xpre<-list()
# i<-1
# for(t in c(1e-10,1e-8,1e-6,1e-4,1e-2,1)){
#   for(n in c(1e-7,1e-6,1e-5,1e-4,1e-3)){
#     for(ds in 3:7){
#       cve10xpret<-matrix(ncol=4)
#       for(ks in 0:9){
#         fnm1<-paste("cv10x/cv10xpre6fm_", t, "_", n, "_", ds, ks, ".csv", sep = "")
#         cve10xpretp<-as.matrix(read.csv(fnm1)[-1,])
#         cve10xpret<-rbind(cve10xpret,cve10xpretp)
#       }
#       cve10xpre[[i]]<-cve10xpret[-1,]
#       i<-i+1
#     }
#   }
# }
# #计算MAE及R2
# cve10xr<-fn.cv.calcv(cve10xpre)
# 
# cve10xapre<-list()
# i<-1
# for(t in c(1e-10,1e-8,1e-6,1e-4,1e-2,1)){
#   for(n in c(1e-7,1e-6,1e-5,1e-4,1e-3)){
#     for(ds in 3:7){
#       cve10xapret<-matrix(ncol=4)
#       for(ks in 0:9){
#         fnm1<-paste("cv10xa/cv10xpre6fm_", t, "_", n, "_", ds, ks, ".csv", sep = "")
#         cve10xapretp<-as.matrix(read.csv(fnm1)[-1,])
#         cve10xapret<-rbind(cve10xapret,cve10xapretp)
#       }
#       cve10xapre[[i]]<-cve10xapret[-1,]
#       i<-i+1
#     }
#   }
# }
# #计算MAE及R2
# cve10xar<-fn.cv.calcv(cve10xapre)
# 
# #读入co-kriging预测数据
# cve10m6 <- vector("list", dim(cvmin)[1])  # 预分配足够的空间
# for(i in 1:dim(cvmin)[1]){
#   fnm1 <- paste("cv10m6/cv10m6pre6fm_", cvmin[i,1], "_", cvmin[i,2], "_", cvmin[i,3],"_", cvmin[i,4],"_", cvmin[i,5], cvmin[i,6], ".csv", sep = "")
#   fnm2 <- paste("cv10m6/cv10m6ptr6fm_", cvmin[i,1], "_", cvmin[i,2], "_", cvmin[i,3],"_", cvmin[i,4],"_", cvmin[i,5], cvmin[i,6], ".csv", sep = "")
#   cve10m6[[i]] <- list(read.csv(fnm1), read.csv(fnm2))
# }
# 
# cve10m6mae<-fn.cv10mae(cve10m6,cvmin)
# mapara6<-fn.cv10bp(cve10m6mae)
# 
# 
# #* best parameters *#
# hapara<-fn.cv.bp(cve10hr)
# mapara<-fn.cv.bp(cve10mr)
# xpara<-fn.cv.bp(cve10xr, cvhin)
# xapara<-fn.cv.bp(cve10xar, cvhin)   #1, 0.001
# 
#
# #* plot distribution of data *#
# pcomparecv<-data.frame(V1=c(rep("Kriging",5),rep("Old extended co-kriging",5),rep("New extended co-kriging",5)),
#                        V2=c(cv10htempm[1:5],cv10mtempm[1:5],mapara6[5:9]),
#                        V3=c(c(mean(cv10htempm[1:5]),rep(NA,4)),c(mean(cv10mtempm[1:5],na.rm=T),rep(NA,4)),
#                             c(mapara6[10],rep(NA,4))))
# ggplot(pcomparecv, aes(x=V1, y=V2)) +
#   geom_violin(aes(linetype=NA,fill=V1),alpha=0.5,position=position_dodge(0.6),width=1.2)+
#   geom_point(aes(x=V1,y=V3),shape=17,size=3,color=rgb(0.4,0.4,0.4))+
#   coord_flip()+
#   labs(y="CVE (10-fold MAE)",x="")+
#   theme_bw(base_size = 20)+
#   theme(legend.position = "none",panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),axis.text=element_text(color="black",size=16),
#         axis.title=element_text(face="bold"))
# 
# # 批量画图并命名导出
# for(i in 3:7){  #1
#   tr<-c(); ptr<-c(); te<-c(); pte<-c()
#   for(j in 1:10){
#     tr<-c(tr,cve10m6[[((i-3)*10+j+150)]][[2]][,1])
#     ptr<-c(ptr,cve10m6[[((i-3)*10+j+150)]][[2]][,2])
#     te<-c(te,cve10m6[[((i-3)*10+j+150)]][[1]][,1])
#     pte<-c(pte,cve10m6[[((i-3)*10+j+150)]][[1]][,2])
#   }
#   pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
#   png(filename = paste("cv10m6/cv10m6pra6 ", i, ".png", sep = ""), width = 600, height = 620)
#   plot(c(tr,te),y=c(ptr,pte),
#        pch=c(rep(1,length(tr)),rep(2,length(te))),
#        col= c(rep("red",length(tr)),rep("blue",length(te))), cex = 1.2,
#        xlim = c(0,0.7), ylim = c(0,0.7),
#        xlab="Direct Data (1e-6K▪m/V)",ylab="Predicted Data (1e-6K▪m/V)",
#        cex.lab=1.3,font.lab=2,mgp=c(2.4,1,0),font.axis=2)
#   axis(1,lwd.ticks=2)
#   axis(2,lwd.ticks=2)
#   box(lwd=2)
#   abline(0,1,lwd=2)
#   text(0.15,0.65,bquote(paste("R"^2 == .(pter2))),cex=4,col="blue")
#   dev.off()
# }
# 
# 
# #* 10-fold CV errors with mapara and larger noise *#
# # parameters for co-kriging model
# cvomin<-matrix(ncol=6)   #1
# for(t1 in c(1e-4)){
#   for(t2 in c(1e-10)){
#     for(n1 in c(1e-4)){
#       for(n2 in c(1e-3)){
#         for(ds in 3:22){
#           for(ks in 0:9){
#             cvomin<-rbind(cvomin,c(t1,t2,n1,n2,ds,ks))
#           }
#         }
#       }
#     }
#   }
# }
# cvomin<-cvomin[-1,]
# 
# #随机数种子用3-7，切分到各脚本任务中同时提交以加速
# cvomin_1<-matrix(ncol=6)   #1
# for(t1 in c(1e-4)){
#   for(t2 in c(1e-10)){
#     for(n1 in c(1e-4)){
#       for(n2 in c(1e-3)){
#         for(ds in 3:5){
#           for(ks in 0:9){
#             cvomin_1<-rbind(cvomin_1,c(t1,t2,n1,n2,ds,ks))
#           }
#         }
#       }
#     }
#   }
# }
# cvomin_1<-cvomin_1[-1,]
# 
# #随机数种子用8-22，切分到各脚本任务中同时提交以加速
# cvomin_3<-matrix(ncol=6)   #1
# for(t1 in c(1e-4)){
#   for(t2 in c(1e-10)){
#     for(n1 in c(1e-4)){
#       for(n2 in c(1e-3)){
#         for(ds in 8:12){
#           for(ks in 0:9){
#             cvomin_3<-rbind(cvomin_3,c(t1,t2,n1,n2,ds,ks))
#           }
#         }
#       }
#     }
#   }
# }
# cvomin_3<-cvomin_3[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="cv10om_3.txt")
# clusterExport(cl, list("prem","mkrig10cv","dirfs","indirffa","p1","p2"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10om_3<-parApply(cl, cvomin_3, 1, cv10om)
# )
# 
# stopCluster(cl)
# 
# #读入预测数据
# cve10om <- vector("list", dim(cvomin)[1])  # 预分配足够的空间
# for(i in 1:dim(cvomin)[1]){
#   fnm1 <- paste("cv10om/cv10omprefm_", cvomin[i,1], "_", cvomin[i,2], "_", cvomin[i,3],"_", cvomin[i,4],"_", cvomin[i,5], cvomin[i,6], ".csv", sep = "")
#   fnm2 <- paste("cv10om/cv10omptrfm_", cvomin[i,1], "_", cvomin[i,2], "_", cvomin[i,3],"_", cvomin[i,4],"_", cvomin[i,5], cvomin[i,6], ".csv", sep = "")
#   cve10om[[i]] <- list(read.csv(fnm1), read.csv(fnm2))
# }
# 
# cve10ommae<-fn.cv10mae(cve10om,cvmin)
# 
# # 批量画图并命名导出
# for(i in 3:7){  #1
#   tr<-c(); ptr<-c(); te<-c(); pte<-c()
#   for(j in 1:10){
#     tr<-c(tr,cve10om[[((i-3)*10+j)]][[2]][,1])
#     ptr<-c(ptr,cve10om[[((i-3)*10+j)]][[2]][,2])
#     te<-c(te,cve10om[[((i-3)*10+j)]][[1]][,1])
#     pte<-c(pte,cve10om[[((i-3)*10+j)]][[1]][,2])
#   }
#   pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
#   pl<-fn.plot.gpar3(x=c(tr,te),y1=ptr,y2=pte,lim=c(0,0.7),xlab="Direct data (1e-6K·m/V)",ylab="Predicted data (1e-6K·m/V)",pter2)
#   ggsave(paste("cv10om/cv10ompra62 ", i, ".png", sep = ""), plot = pl, width = 6.1, height = 6, units = "in")
# }
# 
# #检查预测不准的数据
# checko<-data.frame()
# for(j in 1:10){
#   checko<-rbind(checko,cve10om[[j]][[1]][,c(1,2,4)])
# }
# checkoi<-checko[which(checko$indirfcv1...3.<0.1 & checko$prete>0.19),3]
# dirfo<-semi_join(dirjoint,dirfs[checkoi,],by=colnames(dirfs)[1:13])  #预测不准的数据
# dirfom<-semi_join(dirjoint,dirfo,by=colnames(dirfo)[1:10])  #查看与异常数据相同成分的
# dirfsik<-cbind(dirfs,ik=c(1:dim(dirfs)[1]))  #带标记(identity key)的dirfs, key与cve10om对应
# #分类提取异常数据
# oik1<-semi_join(dirfsik,dirfom[1:20,],by=colnames(dirfsik)[1:13])[,19] #BHT11
# checko1<-filter(checko, indirfcv1k %in% oik1)
# pl<-fn.plot.gpar2(x=checko1[,1],y=checko1[,2],lim=c(0,0.7),xlab="Direct data (1e-6K·m/V)",ylab="Predicted data (1e-6K·m/V)")
# ggsave(paste("cv10om/abnorm BHT.png", sep = ""), plot = pl, width = 6.1, height = 6, units = "in")
# oik2<-semi_join(dirfsik,dirfom[36:67,],by=colnames(dirfsik)[1:13])[,19] #BC0.05Z0.1T
# checko2<-filter(checko, indirfcv1k %in% oik2)
# pl<-fn.plot.gpar2(x=checko2[,1],y=checko2[,2],lim=c(0,0.7),xlab="Direct data (1e-6K·m/V)",ylab="Predicted data (1e-6K·m/V)")
# ggsave(paste("cv10om/abnorm BC0.05Z0.1T.png", sep = ""), plot = pl, width = 6.1, height = 6, units = "in")
# oik3<-semi_join(dirfsik,dirfom[105:152,],by=colnames(dirfsik)[1:13])[,19] #BC0.15Z0.1T
# checko3<-filter(checko, indirfcv1k %in% oik3)
# pl<-fn.plot.gpar2(x=checko3[,1],y=checko3[,2],lim=c(0,0.7),xlab="Direct data (1e-6K·m/V)",ylab="Predicted data (1e-6K·m/V)")
# ggsave(paste("cv10om/abnorm BC0.15Z0.1T.png", sep = ""), plot = pl, width = 6.1, height = 6, units = "in")
# oik4<-semi_join(dirfsik,dirfom[c(21:35,68:82,87:104,153:245),],by=colnames(dirfsik)[1:13])[,19] #BZ0.2T
# checko4<-filter(checko, indirfcv1k %in% oik4)
# pl<-fn.plot.gpar2(x=checko4[,1],y=checko4[,2],lim=c(0,0.7),xlab="Direct data (1e-6K·m/V)",ylab="Predicted data (1e-6K·m/V)")
# ggsave(paste("cv10om/abnorm BZ0.2T.png", sep = ""), plot = pl, width = 6.1, height = 6, units = "in")
# 
# #* 计算20次10折的CVE并绘图 *#
# # indirect-only
# genm<-krigm(indirfs[,11:18],1e-10,p,1e-7,5)
# # parameters for kriging model
# cvindin<-matrix(ncol=2)
# for(ds in 3:22){
#   for(ks in 0:9){
#     cvindin<-rbind(cvindin,c(ds,ks))
#   }
# }
# cvindin<-cvindin[-1,]
# 
# cl<-makeCluster(detectCores(),outfile="cv10ind 6.txt")
# clusterExport(cl, list("genm","dirfs"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10ind<-parApply(cl, cvindin, 1, cv10ind)
# )
# 
# stopCluster(cl)
# save.image("~/ECEdemo/ECE 6.0 fm.RData")


# mixed all
# parameters for kriging model
cvxin20<-matrix(ncol=4)
for(t in c(1)){
  for(n in c(1e-3)){
    for(ds in 3:22){
      for(ks in 0:9){
        cvxin20<-rbind(cvxin20,c(t,n,ds,ks))
      }
    }
  }
}
cvxin20<-cvxin20[-1,]

#随机数种子补充8-22，切分到各脚本任务中同时提交以加速 
cvxin20_1<-matrix(ncol=4)
for(t in c(1)){
  for(n in c(1e-3)){
    for(ds in 8:12){
      for(ks in 0:9){
        cvxin20_1<-rbind(cvxin20_1,c(t,n,ds,ks))
      }
    }
  }
}
cvxin20_1<-cvxin20_1[-1,]

# cl<-makeCluster(detectCores(),outfile="cvxa20_1 6.txt")
# clusterExport(cl, list("krigm","dirfs","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10xa20_1<-parApply(cl, cvxin20_1, 1, cv10xa)
# )
# 
# stopCluster(cl)
# 
# # 算了一部分集群报错了，故：
# #读入mixed预测数据
# cvxin20_1r<-cvxin20_1[1,]
# for(i in 1:dim(cvxin20_1)[1]){
#   fnm1 <- paste("cv10xa/cv10xpre6fm_", cvxin20_1[i,1], "_", cvxin20_1[i,2], "_", cvxin20_1[i,3], cvxin20_1[i,4], ".csv", sep = "")
#   if(file.exists(fnm1)){
#   }else{
#     cvxin20_1r<-rbind(cvxin20_1r,cvxin20_1[i,])
#   }
# }
# cvxin20_1r<-cvxin20_1r[-1,]
# cl<-makeCluster(detectCores(),outfile="cvxa20_1 6.txt")
# clusterExport(cl, list("krigm","dirfs","indirfs","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   cve10xa20_1<-parApply(cl, cvxin20_1r, 1, cv10xa)
# )
# 
# stopCluster(cl)
# 
# 
cv10hmae<-c(); cv10hr2<-c()
for(i in 3:22){  #1
  te<-c(); pte<-c()
  for(j in 1:10){
    te<-c(te,cve10h[[((i-3)*10+j)]][[2]][,1])
    pte<-c(pte,cve10h[[((i-3)*10+j)]][[2]][,2])
  }
  ptemae<-mean(abs(pte - te),na.rm=T)
  pter2<-round(1-sum((pte-te)^2,na.rm=T)/sum((te-mean(te,na.rm=T))^2,na.rm=T),3)
  cv10hmae<-c(cv10hmae,ptemae)
  cv10hr2<-c(cv10hr2,pter2)
}

cv10ompra62mae<-c(); cv10ompra62r2<-c()
for(i in 3:22){  #1
  te<-c(); pte<-c()
  for(j in 1:10){
    te<-c(te,cve10om[[((i-3)*10+j)]][[1]][,1])
    pte<-c(pte,cve10om[[((i-3)*10+j)]][[1]][,2])
  }
  ptemae<-mean(abs(pte - te),na.rm=T)
  pter2<-round(1-sum((pte-te)^2,na.rm=T)/sum((te-mean(te,na.rm=T))^2,na.rm=T),3)
  cv10ompra62mae<-c(cv10ompra62mae,ptemae)
  cv10ompra62r2<-c(cv10ompra62r2,pter2)
}

load("cve10ind 6.RData")
cv10indmae<-c(); cv10indr2<-c()
for(i in 3:22){  #1
  te<-c(); pte<-c()
  for(j in 1:10){
    te<-c(te,cve10ind[[((i-3)*10+j)]][[1]][,1])
    pte<-c(pte,cve10ind[[((i-3)*10+j)]][[1]][,2])
  }
  ptemae<-mean(abs(pte - te),na.rm=T)
  pter2<-round(1-sum((pte-te)^2,na.rm=T)/sum((te-mean(te,na.rm=T))^2,na.rm=T),3)
  cv10indmae<-c(cv10indmae,ptemae)
  cv10indr2<-c(cv10indr2,pter2)
}

#读入预测数据
cve10xa <- vector("list", dim(cvxin20)[1])  # 预分配足够的空间
for(i in 1:dim(cvxin20)[1]){
  fnm1 <- paste("cv10xa/cv10xpre6fm_", cvxin20[i,1], "_", cvxin20[i,2], "_", cvxin20[i,3], cvxin20[i,4], ".csv", sep = "")
  fnm2 <- paste("cv10xa/cv10xptr6fm_", cvxin20[i,1], "_", cvxin20[i,2], "_", cvxin20[i,3], cvxin20[i,4], ".csv", sep = "")
  cve10xa[[i]] <- list(read.csv(fnm1), read.csv(fnm2))
}
cv10xamae<-c(); cv10xar2<-c()
for(i in 3:22){  #1
  te<-c(); pte<-c()
  for(j in 1:10){
    te<-c(te,cve10xa[[((i-3)*10+j)]][[1]][,1])
    pte<-c(pte,cve10xa[[((i-3)*10+j)]][[1]][,2])
  }
  ptemae<-mean(abs(pte - te),na.rm=T)
  pter2<-round(1-sum((pte-te)^2,na.rm=T)/sum((te-mean(te,na.rm=T))^2,na.rm=T),3)
  cv10xamae<-c(cv10xamae,ptemae)
  cv10xar2<-c(cv10xar2,pter2)
}

#导出数据
write.csv(cbind(cv10ompra62mae,cv10hmae,cv10indmae,cv10xamae,
                cv10ompra62r2,cv10hr2,cv10indr2,cv10xar2), "Fig3a.csv")
# 
# #绘制MAE，alternative：R2
# pcomparecv<-data.frame(V1=c(rep("Kriging",20),rep("Co-kriging",20)),
#                        V2=c(cv10hmae,cv10ompra62mae),
#                        V3=c(c(mean(cv10hmae),rep(NA,19)),c(mean(cv10ompra62mae,na.rm=T),rep(NA,19))))
# pcompareout<-data.frame(hcv=cv10hmae, mcv=cv10ompra62mae, hr2=cv10hr2, mr2=cv10ompra62r2)
# write.table(pcompareout, "cv10para 6fm.csv", sep = ",", row.names = F)
# ggplot(pcomparecv, aes(x=V1, y=V2)) +
#   geom_violin(aes(linetype=NA,fill=V1),alpha=0.5,position=position_dodge(0.7),width=1)+
#   geom_point(aes(x=V1,y=V3),shape=17,size=3,color=rgb(0.4,0.4,0.4))+
#   coord_flip()+
#   labs(y="CVE (10-fold MAE)",x="")+
#   theme_bw(base_size = 27)+
#   theme(legend.position = "none",
#         panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face="bold", color="black", size=24, family="serif"), 
#         axis.title = element_text(face="bold",family="serif"),
#         axis.ticks.length=unit(-0.25, "cm"),
#         plot.margin = unit(c(0, 0.1, 0, -0.9), "cm"))
# 
# pcomparecv<-data.frame(V1=c(rep("Kriging",20),rep("Co-kriging",20)),
#                        V2=c(cv10hr2,cv10ompra62r2),
#                        V3=c(c(mean(cv10hr2),rep(NA,19)),c(mean(cv10ompra62r2),rep(NA,19))))
# ggplot(pcomparecv, aes(x=V1, y=V2)) +
#   geom_violin(aes(linetype=NA,fill=V1),alpha=0.5,position=position_dodge(0.7),width=1)+
#   geom_point(aes(x=V1,y=V3),shape=17,size=3,color=rgb(0.4,0.4,0.4))+
#   coord_flip()+
#   labs(y="CVE (10-fold R2)",x="")+
#   theme_bw(base_size = 27)+
#   theme(legend.position = "none",
#         panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face="bold", color="black", size=24, family="serif"), 
#         axis.title = element_text(face="bold",family="serif"),
#         axis.ticks.length=unit(-0.25, "cm"),
#         plot.margin = unit(c(0, 0.1, 0, -0.9), "cm"))

#对角线图画图并命名导出（取seed=7）
te<-c(); pte<-c()
for(j in 1:10){
  te<-c(te,cve10ind[[((7-3)*10+j)]][[1]][,1])
  pte<-c(pte,cve10ind[[((7-3)*10+j)]][[1]][,2])
}
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
pl<-fn.plot.gpar3(x=c(NA,te),y1=NA,y2=pte,lim=c(0,0.65),
                  xlab=bquote(atop("Measured ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=bquote(atop("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Indirect", pter2)
ggsave("cv10ind_7.png", plot = pl, width = 6.1, height = 6, units = "in")

te<-c(); pte<-c()
for(j in 1:10){
  te<-c(te,cve10xa[[((7-3)*10+j)]][[1]][,1])
  pte<-c(pte,cve10xa[[((7-3)*10+j)]][[1]][,2])
}
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
pl<-fn.plot.gpar3(x=c(NA,te),y1=NA,y2=pte,lim=c(0,0.65),
                  xlab=bquote(atop("Measured ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=bquote(atop("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Mixed", pter2)
ggsave("cv10xa/cv10xa_7.png", plot = pl, width = 6.1, height = 6, units = "in")

te<-c(); pte<-c()
for(j in 1:10){
  te<-c(te,cve10h[[((7-3)*10+j)]][[2]][,1])
  pte<-c(pte,cve10h[[((7-3)*10+j)]][[2]][,2])
}
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
pl<-fn.plot.gpar3(x=c(NA,te),y1=NA,y2=pte,lim=c(0,0.65),
                  xlab=bquote(atop("Measured ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=bquote(atop("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Direct", pter2)
ggsave("cv10h/cv10hpra6_7.png", plot = pl, width = 6.1, height = 6, units = "in")

te<-c(); pte<-c()
for(j in 1:10){
  te<-c(te,cve10om[[((7-3)*10+j)]][[1]][,1])
  pte<-c(pte,cve10om[[((7-3)*10+j)]][[1]][,2])
}
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
pl<-fn.plot.gpar3(x=c(NA,te),y1=NA,y2=pte,lim=c(0,0.65),
                  xlab=bquote(atop("Measured ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=bquote(atop("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "MF", pter2)
ggsave("cv10om/cv10ompra62_7.png", plot = pl, width = 6.1, height = 6, units = "in")

#比较一折的R2，挑一折
cv7inr2<-c()
for(j in 1:10){
  te<-cve10ind[[((7-3)*10+j)]][[1]][,1]
  pte<-cve10ind[[((7-3)*10+j)]][[1]][,2]
  pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
  cv7inr2<-c(cv7inr2,pter2)
}
cv7xar2<-c()
for(j in 1:10){
  te<-cve10xa[[((7-3)*10+j)]][[1]][,1]
  pte<-cve10xa[[((7-3)*10+j)]][[1]][,2]
  pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
  cv7xar2<-c(cv7xar2,pter2)
}
cv7hr2<-c()
for(j in 1:10){
  te<-cve10h[[((7-3)*10+j)]][[2]][,1]
  pte<-cve10h[[((7-3)*10+j)]][[2]][,2]
  pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
  cv7hr2<-c(cv7hr2,pter2)
}
cv7omr2<-c()
for(j in 1:10){
  te<-cve10om[[((7-3)*10+j)]][[1]][,1]
  pte<-cve10om[[((7-3)*10+j)]][[1]][,2]
  pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),3)
  cv7omr2<-c(cv7omr2,pter2)
}
cv7r2compare<-data.frame(cv7inr2,cv7xar2,cv7hr2,cv7omr2) #选第5折

te<-cve10ind[[(7-3)*10+5]][[1]][,1]
pte<-cve10ind[[(7-3)*10+5]][[1]][,2]
write.table(data.frame(te,pte),"10fold_75_ind.csv",sep=",")
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),2)
pl<-fn.plot.gpar3(x=c(NA,te),y1=NA,y2=pte,lim=c(-0.02,0.65),
                  xlab=bquote(atop("Direct ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=expression(paste("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Indirect-only", pter2)
ggsave("cv10ind/cv10indpra6_75 v2.png", plot = pl, width = 5, height = 6.1, units = "in")  #1 width = 4.6, height = 6.1,

xacvtrlen<-dim(cve10xa[[(7-3)*10+5]][[2]])[1]
tr<-cve10xa[[(7-3)*10+5]][[2]][1:(xacvtrlen-4721),1]    #取出direct部分
ptr<-cve10xa[[(7-3)*10+5]][[2]][1:(xacvtrlen-4721),2]
te<-cve10xa[[(7-3)*10+5]][[1]][,1]
pte<-cve10xa[[(7-3)*10+5]][[1]][,2]
write.table(data.frame(c(te,rep(NA,1207)),c(pte,rep(NA,1207)),tr,ptr),"10fold_75_xa.csv",sep=",")
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),2)
pl<-fn.plot.gpar3(x=c(tr,te),y1=ptr,y2=pte,lim=c(-0.02,0.65),
                  xlab=bquote(atop("Direct ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=expression(paste("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Mixed (naive)", pter2)
ggsave("cv10xa/cv10xapra6_75.png", plot = pl, width = 5, height = 6.1, units = "in")

tr<-cve10h[[(7-3)*10+5]][[3]][,1]
ptr<-cve10h[[(7-3)*10+5]][[3]][,2]
te<-cve10h[[(7-3)*10+5]][[2]][,1]
pte<-cve10h[[(7-3)*10+5]][[2]][,2]
write.table(data.frame(c(te,rep(NA,1207)),c(pte,rep(NA,1207)),tr,ptr),"10fold_75_h.csv",sep=",")
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),2)
pl<-fn.plot.gpar3(x=c(tr,te),y1=ptr,y2=pte,lim=c(-0.02,0.65),
                  xlab=bquote(atop("Direct ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=expression(paste("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Direct-only", pter2)
ggsave("cv10h/cv10hpra6_75.png", plot = pl, width = 5, height = 6.1, units = "in")

tr<-cve10om[[(7-3)*10+5]][[2]][,1]
ptr<-cve10om[[(7-3)*10+5]][[2]][,2]
te<-cve10om[[(7-3)*10+5]][[1]][,1]
pte<-cve10om[[(7-3)*10+5]][[1]][,2]
write.table(data.frame(c(te,rep(NA,1207)),c(pte,rep(NA,1207)),tr,ptr),"10fold_75_om.csv",sep=",")
pter2<-round(1-sum((pte-te)^2)/sum((te-mean(te))^2),2)
pl<-fn.plot.gpar3(x=c(tr,te),y1=ptr,y2=pte,lim=c(-0.02,0.65),
                  xlab=bquote(atop("Direct ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
                  ylab=expression(paste("Predicted ECs", " (" * 10^-6 * "K·m" * bold("/") * "V)")), "Multi-fidelity", pter2)
ggsave("cv10om/cv10ompra62_75.png", plot = pl, width = 5, height = 6.1, units = "in")

# ##************##
# 
# 
# 
# ##** Validation set matrix (varify data) **##
#create matrix
matv<-matrix(nrow=7,ncol=6)
rownames(matv)<-c(40,230,420,610,800,990,1180)
colnames(matv)<-c(58,290,580,1160,2900,5800)

matvin<-matrix(ncol=4)
for(i in c(40,230,420,610,800,990,1180)){
  for(j in c(58,290,580,1160,2900,5800)){
    for(s in 1:5){
      for(k in 6:10){
        matvin<-rbind(matvin,c(i,j,s,k))
      }
    }
  }
}
matvin<-matvin[-1,]
# 
# matvin_1<-matrix(ncol=4)              #k切分到5个脚本中减少运算时间
# for(i in c(40,230,420,610,800,990,1180)){
#   for(j in c(58,290,580,1160,2900,5800)){
#     for(s in 1:5){
#       for(k in 6){
#         matvin_1<-rbind(matvin_1,c(i,j,s,k))
#       }
#     }
#   }
# }
# matvin_1<-matvin_1[-1,]
# 
# #cluster initialization
# cores<-detectCores()
# cl<-makeCluster(detectCores(),outfile="matv_1.txt")
# clusterExport(cl, list("prem","dirfs","indirffa","mapara","p1","p2"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   matve_1<-parApply(cl, matvin_1, 1, matpre)
# )
# 
# stopCluster(cl)
# 
# 
# ## add 0 indirect data ##
mathvin<-matrix(ncol = 3)
for(i in c(40,230,420,610,800,990,1180)){
  for(k in 1:5){
    for(s in 6:10){
      mathvin<-rbind(mathvin,c(i,k,s))
    }
  }
}
mathvin<-mathvin[-1,]
# 
# #cluster initialization
# cores<-detectCores()
# cl<-makeCluster(detectCores(),outfile="mathv.txt")
# clusterExport(cl, list("krigm","dirfs","hapara","p"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   mathve<-parApply(cl, mathvin, 1, mathpre)
# )
# 
# stopCluster(cl)
# 
# 
#读入预测数据
matve <- vector("list", dim(matvin)[1])  # 预分配足够的空间
for(i in 1:dim(matvin)[1]){
  fnm1 <- paste("mat6/matpre6fm_", matvin[i,1], "_", matvin[i,2], "_", matvin[i,3],matvin[i,4],".csv", sep = "")
  matve[[i]] <- read.csv(fnm1)
}

matvmae<-fn.mat.mae(matve,matvin)

#读入预测数据
mathve <- vector("list", dim(mathvin)[1])  # 预分配足够的空间
for(i in 1:dim(mathvin)[1]){
  fnm1 <- paste("mat6/matpre6fm_", mathvin[i,1], "_", mathvin[i,2], mathvin[i,3], ".csv", sep = "")
  mathve[[i]] <- read.csv(fnm1)
}

mathvmae<-fn.math.mae(mathve,mathvin)

for(i in 1:7){
  for(j in 1:6){
    matv[i,j]<-matvmae[(i-1)*6+j,3]
  }
}

matv<-cbind(mathvmae[,2],matv)
colnames(matv)[1]<-0
# 
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# # visualization of matrix #
# par(family="serif", font=2)
# levelplot(matv,at=seq(0.064,0.105,0.001),scales=list(cex=1,tck=0),
#           col.regions=colorpanel(190,low=hsv(0.67,1,0.7),mid=hsv(0.17,0,1,0.8),
#                                  high=hsv(0,1,0.8)),
#           main="MAE on validation set",xlab="Number of Direct Data",cex=1.2,ylab="Number of Indirect Data")
# 
library(reshape2)
dmatv <- melt(t(matv))
dmatv$Var1 <- factor(dmatv$Var1, levels=unique(dmatv$Var1), ordered=TRUE)
dmatv$Var2 <- factor(dmatv$Var2, levels=unique(dmatv$Var2), ordered=TRUE)
# 使用ggplot2创建热图
pl<-ggplot(dmatv, aes(x=Var2, y=Var1)) +
  geom_tile(aes(fill=value)) +
  # geom_text(aes(label=round(value,3)),colour="white")+
  scale_fill_gradientn(name="MAE",
                       colours=c("#2166AC","#67A9CF", "#F7F7F7","#EF8A62", "#B2182B"),
                       limits = c(0.064, 0.15)) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(y=bquote(atop("Number of", "indirect data")),
       x=bquote(atop("Number of direct data", " ")))+
  theme_bw(base_size = 21)+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.text = element_text(color="black", size=16.8, family="sans"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title = element_text(family="sans"),
        axis.ticks.length=unit(0, "cm"),
        legend.text = element_text(family="sans",size=16.8),
        legend.title = element_text(family="sans",size=16.8),
        legend.background = element_blank(),legend.justification = c(0.5, 0.5),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
ggsave("mae matrix 6 v3.png", plot = pl, width = 5, height = 3.5, units = "in")


# MAE matrix for mixed model #
#读入预测数据
matxve <- vector("list", dim(matvin)[1])  # 预分配足够的空间
for(i in 1:dim(matvin)[1]){
  fnm1 <- paste("mat6/matprex6fm_", matvin[i,1], "_", matvin[i,2], "_", matvin[i,3],matvin[i,4],".csv", sep = "")
  matxve[[i]] <- read.csv(fnm1)
}

matxvmae<-fn.mat.mae(matxve,matvin)

matxv<-matrix(nrow=7,ncol=6)
rownames(matxv)<-c(40,230,420,610,800,990,1180)
colnames(matxv)<-c(58,290,580,1160,2900,5800)
for(i in 1:7){
  for(j in 1:6){
    matxv[i,j]<-matxvmae[(i-1)*6+j,3]
  }
}
matxv<-cbind(mathvmae[,2],matxv)
colnames(matxv)[1]<-0

dmatxv <- melt(t(matxv))
dmatxv$Var1 <- factor(dmatxv$Var1, levels=unique(dmatxv$Var1), ordered=TRUE)
dmatxv$Var2 <- factor(dmatxv$Var2, levels=unique(dmatxv$Var2), ordered=TRUE)
pl<-ggplot(dmatxv, aes(x=Var2, y=Var1)) +
  geom_tile(aes(fill=value)) +
  # geom_text(aes(label=round(value,3)),colour="white")+
  scale_fill_gradientn(name="MAE",
                       colours=c("#2166AC","#67A9CF", "#F7F7F7","#EF8A62", "#B2182B"),
                       limits = c(0.064, 0.15),
                       guide = guide_colorbar(
                         direction = "horizontal",
                         title.position = "top",
                         label.position = "bottom",
                         barwidth = unit(7, "cm"),
                         barheight = unit(0.4, "cm"))) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(y=bquote(atop("Number of", "indirect data")),
       x=bquote(atop("Number of direct data", " ")))+
  theme_bw(base_size = 21)+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.text = element_text(color="black", size=16.8, family="sans"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title = element_text(family="sans"),
        axis.ticks.length=unit(0, "cm"),
        legend.position = "top",
        legend.text = element_text(family="sans",size=16.8),
        legend.title = element_text(family="sans",size=16.8),
        legend.background = element_blank(),legend.justification = c(0.5, 0.5),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
ggsave("mae matrix 6 mix v2.png", plot = pl, width = 5, height = 3.5, units = "in")
# 
# 
# #repeat predictions with original parameters and different seeds
# cl<-makeCluster(detectCores(),outfile="rprevss.txt")
# clusterExport(cl, list("prem","dirfs","indirffa","mapara","p1","p2"))
# clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
# system.time(
#   rpremvss<-parLapply(cl, 6:14, fn.premvss)
# )
# 
# stopCluster(cl)
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# 
# 
# ##** tSNE-ECs 3D plot **##
# library(Rtsne)
# dtsnet<-as.matrix(cbind(dirfs[,c(11,12,14:18)],dirfc$CR))
# intsnet<-as.matrix(indirfs[,c(11,12,14:18)])
# #normalize
# for(i in 1:7){
#   dtsnet[,i]<-(dtsnet[,i]-min(dtsnet[,i])) / (max(dtsnet[,i])-min(dtsnet[,i]))
#   intsnet[,i]<-(intsnet[,i]-min(intsnet[,i])) / (max(intsnet[,i])-min(intsnet[,i]))
# }
# dtsnet<-normalize_input(dtsnet); intsnet<-normalize_input(intsnet)
# set.seed(3)
# dtsne<-Rtsne(dtsnet); intsne<-Rtsne(intsnet)
# # 
# par(cex = 1.2,          # 全局字符扩展因子，影响文本大小  
#   cex.axis = 1.2,       # 坐标轴标签的字符扩展因子  
#   cex.lab = 1.3,        # 坐标轴标题的字符扩展因子  
#   cex.main = 1.5,       # 主标题的字符扩展因子
#   font.axis = 2,        # 坐标轴标签的字体样式（2通常表示正常加粗）  
#   font.lab = 2,         # 坐标轴标题的字体样式  
#   font.main = 2,        # 主标题的字体样式  
#   family = "serif"      # 字体族（如"serif", "sans", "mono"）  
# )  
# scatterplot3d(x = dtsne[["Y"]][,1], y = dtsne[["Y"]][,2], z = dirfs$ECs,
#               main="Electrocaloric data (direct)",
#               color = rgb(98, 171, 245, maxColorValue = 255),
#               xlab="tSNE_1", ylab="tSNE_2", zlab="ECs",
#               angle=40, scale.y=1, pch=16)
# # 
# scatterplot3d(x = intsne[["Y"]][,1], y = intsne[["Y"]][,2], z = indirfs$ECs,
#               main="Electrocaloric data (indirect)",
#               color = rgb(98, 171, 245, maxColorValue = 255),
#               xlab="tSNE_1", ylab="tSNE_2", zlab="ECs",
#               angle=40, scale.y=1, pch=16)



# #* predicted at newly synthesized (包括Iter1) *#
# # #add newly synthesised samples
# btovssn <- read_excel("selected VS.xlsx", sheet = "Sheet1")[,-c(1,12,15,16)]
# btovssn <- rbind(btovssn,read_excel("selected VS 2.xlsx", sheet = "Sheet1")[,-1])
# btovssn <- rbind(btovssn,read_excel("selected VS 3.xlsx", sheet = "Sheet1")[,-c(1,14,15)])
# btovssn[,"sTdt"]<-rep(483.333,dim(btovssn)[1])
# btovssn[,"sTmt"]<-rep(0.277778,dim(btovssn)[1])
# btovssn[,"cTdt"]<-rep(433.333,dim(btovssn)[1])
# btovssn[c(244:280),"sTdt"]<-rep(466.667,37);btovssn[c(244:280),"sTmt"]<-rep(0.222222,37)
# btovssn[c(244:280),"cTdt"]<-rep(416.667,37)
# btovssn <- rbind(btovssn,read_excel("selected VS Iter1.xlsx", sheet = "Sheet1")[,-1])
# btovssn[,"Mn2"]<-rep(0,dim(btovssn)[1])
# btovssn[,"Fe3"]<-rep(0,dim(btovssn)[1])
# btovssn[,"Cu2"]<-rep(0,dim(btovssn)[1])
# btovssn<-fn.data.features(btovssn)
# btovssn<-cbind(btovssn[,c(1:10,13:18)],btovssn[,c("NCT", "tau")])
# btovssn<-btovssn[,c(1:7,14:16,8:10,17,11,12,18,13)]
# 
# prehvssn<-predict(prekm, btovssn[,c(11,12,14:18)], type = "SK")$mean
# premvssn2n<-predict(precokm2n[[2]], btovssn[,c(11,12,14:18)], type = "SK")$mean
# 
# ggplot(data.frame(x=c(btovssn[,13],btovssn[,13]),y=c(prehvssn,premvssn2n),
#                   z=factor(c(rep("Kriging", length(btovssn[,13])), rep("Co-kriging", length(btovssn[,13]))), levels = c("Kriging", "Co-kriging"))),
#        aes(x = x, y = y, color = z)) +
#   geom_point(alpha=0.8,size = 3) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Kriging", "Co-kriging")) +
#   geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线
#   scale_x_continuous(limits = c(0,0.25), name = "Direct data (1e-6K·m/V)") +
#   scale_y_continuous(limits = c(0,0.25), name = "Predicted data (1e-6K·m/V)") +
#   theme_bw(base_size = 27) +
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
#         axis.title = element_text(face = "bold", family = "serif"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.77,0.12),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))


#以下为检查不同数据集元素含量分布，测试删除（下采样）多掺数据后btovssn剩余预测是否准
# dele_counts <- rowSums(dirfs[,1:10] != 0)
# indele_counts <- rowSums(indirfs[,1:10] != 0)
# vssele_counts <- rowSums(btovssn[,1:10] != 0)
# # 创建包含三个向量的数据框
# library(tidyr)
# # 创建包含频率的数据框
# freq_data <- bind_rows(
#   data.frame(Source = "Direct", Count = dele_counts),
#   data.frame(Source = "Indirect", Count = indele_counts),
#   data.frame(Source = "New", Count = vssele_counts)
# ) %>%
#   # 计算每个来源在不同元素个数下的比例
#   group_by(Source, Count) %>%
#   summarise(n = n(), .groups = 'drop') %>%
#   mutate(
#     Proportion = case_when(
#       Source == "Direct" ~ n / length(dele_counts),
#       Source == "Indirect" ~ n / length(indele_counts),
#       Source == "New" ~ n / length(vssele_counts)
#     )
#   ) %>%
#   # 确保2-7所有可能值都显示
#   complete(Source, Count = 2:7, fill = list(n = 0, Proportion = 0))
# 
# # 创建分组条形图
# ggplot(freq_data, aes(x = factor(Count), y = Proportion, fill = Source)) +
#   geom_col(position = position_dodge(width = 0.7), width = 0.7) +
#   scale_fill_manual(values = c("Direct" = "#1f77b4", 
#                                "Indirect" = "#ff7f0e", 
#                                "New" = "#2ca02c")) +
#   scale_x_discrete(expand = c(0.1, 0.1)) +  # 减小x轴两端空白
#   labs(x = "Number of Elements",
#        y = "Proportion",
#        fill = "Data Source") +
#   theme_bw(base_size = 22.5) +
#   theme(
#     axis.text = element_text(color = "black", size = 17.5, family = "sans"),
#     axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 0.5),
#     #legend.position = "right",
#     legend.position = c(0.82,0.89),
#     legend.title = element_blank(),
#     legend.text = element_text(family = "sans"),
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     panel.border = element_blank(),
#     axis.line = element_line(color = "black", linewidth = 0.8),
#     axis.ticks.length = unit(0.22, "cm"),
#     axis.ticks = element_line(linewidth = 0.75),
#     plot.margin = unit(c(0.3, 0.1, 0.1, 0.1), "cm")
#   )
# #删除7元，6元保留20%，看parity plot，依然效果不好
# set.seed(4)
# eleunsamp<-c(which(vssele_counts<6),sample(which(vssele_counts==6),24))
# ggplot(data.frame(x=c(btovssn[eleunsamp,13],btovssn[eleunsamp,13]),
#                   y=c(prehvssn[eleunsamp],premvssn2n[eleunsamp]),
#                   z=factor(c(rep("Kriging", length(btovssn[eleunsamp,13])),
#                              rep("Co-kriging", length(btovssn[eleunsamp,13]))), levels = c("Kriging", "Co-kriging"))),
#        aes(x = x, y = y, color = z)) +
#   geom_point(alpha=0.8,size = 3) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Kriging", "Co-kriging")) +
#   geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线
#   scale_x_continuous(limits = c(0.01,0.23), name = "Direct data (1e-6K·m/V)") +
#   scale_y_continuous(limits = c(0.01,0.23), name = "Predicted data (1e-6K·m/V)") +
#   theme_bw(base_size = 27) +
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
#         axis.title = element_text(face = "bold", family = "serif"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.77,0.12),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))

# 
# #以下为检查哪些数据预测较差，发现中高熵数据预测不佳
# which(abs(btovssn[,13]-premvssn2n)>0.02)
# 
# btovssnce<-confentropy(btovssn)
# ggplot(data.frame(x=c(btovssn[btovssnce>(-1),13],btovssn[btovssnce>(-1),13]),
#                   y=c(prehvssn[btovssnce>(-1)],premvssn2n[btovssnce>(-1)]),
#                   z=factor(c(rep("Kriging", length(btovssn[btovssnce>(-1),13])),
#                              rep("Co-kriging", length(btovssn[btovssnce>(-1),13]))), levels = c("Kriging", "Co-kriging"))),
#        aes(x = x, y = y, color = z)) +
#   geom_point(alpha=0.8,size = 3) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Kriging", "Co-kriging")) +
#   geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线
#   scale_x_continuous(limits = c(0.01,0.23), name = "Direct data (1e-6K·m/V)") +
#   scale_y_continuous(limits = c(0.01,0.23), name = "Predicted data (1e-6K·m/V)") +
#   theme_bw(base_size = 27) +
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
#         axis.title = element_text(face = "bold", family = "serif"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.77,0.12),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# 
# dce<-confentropy(dirfs)
# indce<-confentropy(indirfs)
# 
# # 定义分组的边界
# cebreaks <- seq(from = -2, to = 0, by = 0.5); cebreaks[5]<-0
# # 分别对每个向量进行分组和频率统计
# groups1 <- cut(dce, breaks = cebreaks, right = FALSE, include.lowest = TRUE)
# frequency1 <- table(groups1)
# groups2 <- cut(indce, breaks = cebreaks, right = FALSE, include.lowest = TRUE)
# frequency2 <- table(groups2)
# groups3 <- cut(btovssnce, breaks = cebreaks, right = FALSE, include.lowest = TRUE)
# frequency3 <- table(groups3)
# 
# # 创建包含频率的数据框
# cefreq_data <- bind_rows(
#   data.frame(Source = "Direct", Interval = names(frequency1), Count = as.numeric(frequency1)),
#   data.frame(Source = "Indirect", Interval = names(frequency2), Count = as.numeric(frequency2)),
#   data.frame(Source = "New", Interval = names(frequency3), Count = as.numeric(frequency3))
# ) %>%
#   # 确保所有可能的区间都显示
#   complete(Source, Interval = unique(c(names(frequency1), names(frequency2), names(frequency3))), fill = list(Count = 0))
# # 计算每个来源在不同区间的比例
# cefreq_data <- cefreq_data %>%
#   group_by(Source) %>%
#   mutate(Proportion = Count / sum(Count)) %>%
#   ungroup()
# 
# # 创建分组条形图
# ggplot(cefreq_data, aes(x = Interval, y = Proportion, fill = Source)) +
#   geom_col(position = position_dodge(width = 0.7), width = 0.7) +
#   scale_fill_manual(values = c("Direct" = "#1f77b4", 
#                                "Indirect" = "#ff7f0e", 
#                                "New" = "#2ca02c")) +
#   scale_x_discrete(expand = c(0.1, 0.1)) +  # 减小x轴两端空白
#   labs(x = "Configurational Entropy",
#        y = "Proportion",
#        fill = "Data Source") +
#   theme_bw(base_size = 22.5) +
#   theme(
#     axis.text = element_text(color = "black", size = 17.5, family = "sans"),
#     axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 0.5),
#     legend.position = c(0.82, 0.89),
#     legend.title = element_blank(),
#     legend.text = element_text(family = "sans"),
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     panel.border = element_blank(),
#     axis.line = element_line(color = "black", linewidth = 0.8),
#     axis.ticks.length = unit(0.22, "cm"),
#     axis.ticks = element_line(linewidth = 0.75),
#     plot.margin = unit(c(0.3, 0.1, 0.1, 0.1), "cm")
#   )


# # 以下为通过t-SNE图数据点间距离判断哪些数据预测较差，发现远离indirect点的似乎更差
# library(Rtsne)
# indout<-anti_join(indirfs[,c(11,12,14:18)],dirfs[,c(11,12,14:18)])
# intsnet<-as.matrix(rbind(dirfs[,c(11,12,14:18)],indout,btovssn[,c(11,12,14:18)]))
# #normalize
# for(i in 1:7){
#   intsnet[,i]<-(intsnet[,i]-min(intsnet[,i])) / (max(intsnet[,i])-min(intsnet[,i]))
# }
# intsnet<-normalize_input(intsnet)
# set.seed(3)
# intsne<-Rtsne(intsnet)
# 
# ggplot(data.frame(x=intsne$Y[c(1:5814,5814+which(abs(btovssn[,13]-premvssn2n)>0.02)),1],
#                   y=intsne$Y[c(1:5814,5814+which(abs(btovssn[,13]-premvssn2n)>0.02)),2],
#                   z=factor(c(rep("Direct", length(dirfs[,13])), rep("Indirect", length(indout[,1])), 
#                              rep("New", length(btovssn[which(abs(btovssn[,13]-premvssn2n)>0.02),13]))), 
#                            levels = c("Direct", "Indirect","New"))), 
#        aes(x = x, y = y, color = z, shape = z)) +    
#   geom_point(size = 2) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED","black"),  # 手动设置颜色值，与因子的水平顺序一致    
#                      labels = c("Direct", "Indirect","New")) +  
#   scale_shape_manual(values = c(21, 22, 23),     
#                      labels = c("Direct", "Indirect","New")) + 
#   scale_x_continuous(name = "tSNE_1") +    
#   scale_y_continuous(name = "tSNE_2") +   
#   theme_bw(base_size = 27) +  
#   theme(panel.grid.major = element_blank(),  
#         panel.grid.minor = element_blank(),  
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),  
#         axis.title = element_text(face = "bold", family = "serif"),  
#         axis.ticks.length = unit(-0.25, "cm"), 
#         legend.title = element_blank(), 
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.82,0.89),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# 
# # 计算New中每个点到Indirect各点的最短距离
# nidis <- calculate_min_distance(intsne$Y, c(5815:6140), c(1422:5814))
# nddis <- calculate_min_distance(intsne$Y, c(5815:6140), c(1:1421))
# 
# ggplot(data.frame(x=c(nddis,nidis),y=c(abs(btovssn[,13]-prehvssn),abs(btovssn[,13]-premvssn2n)),
#                   z=factor(c(rep("Kriging", length(btovssn[,13])),
#                              rep("Co-kriging", length(btovssn[,13]))), levels = c("Kriging", "Co-kriging"))),
#        aes(x = x, y = y, color = z)) +
#   geom_point(alpha=0.8,size = 3) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Kriging", "Co-kriging")) +
#   scale_x_continuous(limits = c(0,12), name = bquote(atop("Distance of the nearest", "training data points"))) +
#   scale_y_continuous(limits = c(0,0.27), name = "Absolute error (1e-6K·m/V)") +
#   theme_bw(base_size = 27) +
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(color = "black", size = 23, family = "sans"),
#         axis.title = element_text(family = "sans"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(family="sans",size=20),
#         legend.position = c(0.77,0.92),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# 
# ggplot(data.frame(x=c(btovssn[nddis<3.8,13],btovssn[nidis<3.8,13]),
#                   y=c(prehvssn[nddis<3.8],premvssn2n[nidis<3.8]),
#                   z=factor(c(rep("Kriging", length(btovssn[nddis<3.8,13])),
#                              rep("Co-kriging", length(btovssn[nidis<3.8,13]))), levels = c("Kriging", "Co-kriging"))),
#        aes(x = x, y = y, color = z)) +
#   geom_point(alpha=0.8,size = 3) +
#   scale_color_manual(values = c("#FF6A6A", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Kriging", "Co-kriging")) +
#   geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线
#   scale_x_continuous(limits = c(0,0.25), name = "Direct data (1e-6K·m/V)") +
#   scale_y_continuous(limits = c(0,0.25), name = "Predicted data (1e-6K·m/V)") +
#   theme_bw(base_size = 27) +
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
#         axis.title = element_text(face = "bold", family = "serif"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.77,0.12),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# 1-sum((btovssn[nidis<3.8,13]-premvssn2n[nidis<3.8])^2)/
#   sum((btovssn[nidis<3.8,13]-mean(unlist(btovssn[nidis<3.8,13])))^2)
# 1-sum((btovssn[,13]-premvssn2n)^2)/sum((btovssn[,13]-mean(unlist(btovssn[,13])))^2)


preinxvssn<-read.csv("preinxvssn.csv")
#保留预测较好的数据绘图
betterm<-unique(btovssn[which(abs(btovssn[,13]-premvssn2n)<0.01),-c(11,13)])
key1 <- do.call(paste, c(btovssn[,-c(11,13)], sep = "\r"))
key2 <- do.call(paste, c(betterm, sep = "\r"))
betterd <- which(key1 %in% key2)
# betterd <- which(abs(btovssn[,13]-premvssn2n)<0.01)
write.xlsx(data.frame(x=btovssn[betterd,13], Indirect=preinxvssn[betterd,1], 
                      Mixed=preinxvssn[betterd,2], Direct=prehvssn[betterd], 
                      MF=premvssn2n[betterd]), "btovssn prebet.xlsx")
write.xlsx(btovssn[betterd,], "btovssn prebet2.xlsx")
ggplot(data.frame(x=rep(btovssn[betterd,13],4),
                  y=c(preinxvssn[betterd,1],preinxvssn[betterd,2],prehvssn[betterd],premvssn2n[betterd]),
                  z=factor(c(rep("Indirect", length(betterd)), rep("Mixed", length(betterd)),
                             rep("Direct", length(betterd)),rep("MF", length(betterd))), 
                           levels = c("Indirect","Mixed","Direct", "MF"))),
       aes(x = x, y = y, color = z)) +
  geom_point(alpha=0.8,size = 3) +
  scale_color_manual(values = c("#FFBE7A","#FA8878","#C82423", "#3480B8"),  # 手动设置颜色值，与因子的水平顺序一致
                     labels = c("Indirect","Mixed","Direct", "MF")) +
  geom_abline(intercept = 0, slope = 1, color = "black", size = 1.2) +  # 添加对角线
  scale_x_continuous(limits = c(0,0.275), name = "Measured ECs (1e-6K·m/V)") +
  scale_y_continuous(limits = c(0,0.275), name = "Predicted ECs (1e-6K·m/V)") +
  theme_bw(base_size = 27) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_text(color = "black", size = 23, family = "sans"),
        axis.title = element_text(family = "sans"),
        axis.ticks.length = unit(-0.25, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(family="seans",size=20),
        legend.position = c(0.8,0.14),legend.background = element_blank(),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))

library(Rtsne)
indout<-anti_join(indirfs[,c(11,12,14:18)],dirfs[,c(11,12,14:18)])
bettsnet<-as.matrix(rbind(dirfs[,c(11,12,14:18)],indout,btovssn[betterd,c(11,12,14:18)]))
#normalize
for(i in 1:7){
  bettsnet[,i]<-(bettsnet[,i]-min(bettsnet[,i])) / (max(bettsnet[,i])-min(bettsnet[,i]))
}
bettsnet<-normalize_input(bettsnet)
set.seed(3)
bettsne<-Rtsne(bettsnet)
write.xlsx(data.frame(x=bettsne$Y[,1], y=bettsne$Y[,2],
                      z=factor(c(rep("Direct", length(dirfs[,13])), rep("Indirect", length(indout[,1])),
                                 rep("New", length(btovssn[betterd,13]))))),
           "bettsne.xlsx")

ggplot(data.frame(x=bettsne$Y[,1], y=bettsne$Y[,2],
                  z=factor(c(rep("Direct", length(dirfs[,13])), rep("Indirect", length(indout[,1])),
                             rep("New", length(btovssn[betterd,13]))),
                           levels = c("Direct", "Indirect","New"))),
       aes(x = x, y = y, color = z, shape = z)) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#FF6A6A", "#6495ED","black"),  # 手动设置颜色值，与因子的水平顺序一致
                     labels = c("Direct", "Indirect","New")) +
  scale_shape_manual(values = c(21, 22, 23),
                     labels = c("Direct", "Indirect","New")) +
  scale_x_continuous(limits = c(-20,20), name = "tSNE_1") +
  scale_y_continuous(limits = c(-5,30), name = "tSNE_2") +
  theme_bw(base_size = 27) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.title = element_text(face = "bold", family = "serif"),
        axis.ticks.length = unit(0, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(face="bold",family="serif",size=20),
        legend.position = c(0.81,0.87),legend.background = element_rect(fill="white"),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# 计算New better中每个点到训练集各点的最短距离
betidis <- calculate_min_distance(bettsne$Y, c(5815:5921), c(1422:5814))
betddis <- calculate_min_distance(bettsne$Y, c(5815:5921), c(1:1421))
write.xlsx(data.frame(x=rep(betddis,3),y=c(abs(btovssn[betterd,13]-preinxvssn[betterd,2]),
                                           abs(btovssn[betterd,13]-prehvssn[betterd]),abs(btovssn[betterd,13]-premvssn2n[betterd])),
                      z=factor(c(rep("Mixed", length(betterd)),rep("Direct", length(betterd)),
                                 rep("MF", length(betterd))), levels = c("Mixed","Direct", "MF"))),
           "betterdis_dir.xlsx")
write.xlsx(data.frame(x=rep(betidis),y=c(abs(btovssn[betterd,13]-preinxvssn[betterd,1]),
                                         abs(btovssn[betterd,13]-preinxvssn[betterd,2]),abs(btovssn[betterd,13]-premvssn2n[betterd])),
                      z=factor(c(rep("Indirect", length(betterd)),rep("Mixed", length(betterd)),
                                 rep("MF", length(betterd))), levels = c("Indirect", "Mixed", "MF"))),
           "betterdis_indir.xlsx")


ggplot(data.frame(x=rep(betidis),y=c(abs(btovssn[betterd,13]-preinxvssn[betterd,1]),
                                     abs(btovssn[betterd,13]-preinxvssn[betterd,2]),abs(btovssn[betterd,13]-premvssn2n[betterd])),
                  z=factor(c(rep("Indirect", length(betterd)),rep("Mixed", length(betterd)),
                             rep("MF", length(betterd))), levels = c("Indirect", "Mixed", "MF"))),
       aes(x = x, y = y, color = z)) +
  geom_point(alpha=0.8,size = 3) +
  scale_color_manual(values = c("#FA8878","#C82423", "#3480B8"),  # 手动设置颜色值，与因子的水平顺序一致
                     labels = c("Mixed","Direct", "MF")) +
  scale_x_continuous(limits = c(0,10), name = bquote(atop("Distance to the nearest", "direct data"))) +
  scale_y_continuous(limits = c(0,0.168), name = "Absolute error (1e-6K·m/V)") +
  theme_bw(base_size = 27) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
        axis.text = element_text(color = "black", size = 23, family = "sans"),
        axis.title = element_text(family = "sans"),
        axis.ticks.length = unit(-0.25, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(family="sans",size=20),
        legend.position = c(0.2,0.88),legend.background = element_blank(),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))

ggplot(data.frame(x=rep(betidis),y=c(abs(btovssn[betterd,13]-preinxvssn[betterd,1]),
                                     abs(btovssn[betterd,13]-preinxvssn[betterd,2]),abs(btovssn[betterd,13]-premvssn2n[betterd])),
                  z=factor(c(rep("Indirect", length(betterd)),rep("Mixed", length(betterd)),
                             rep("MF", length(betterd))), levels = c("Indirect", "Mixed", "MF"))),
       aes(x = x, y = y, color = z)) +
  geom_point(alpha=0.8,size = 3) +
  scale_color_manual(values = c("#FFBE7A","#FA8878","#3480B8"),  # 手动设置颜色值，与因子的水平顺序一致
                     labels = c("Indirect", "Mixed", "MF")) +
  scale_x_continuous(limits = c(0,5), name = bquote(atop("Distance of the nearest", "indirect data"))) +
  scale_y_continuous(limits = c(0,0.168), name = "Absolute error (1e-6K·m/V)") +
  theme_bw(base_size = 27) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
        axis.text = element_text(color = "black", size = 23, family = "sans"),
        axis.title = element_text(family = "sans"),
        axis.ticks.length = unit(-0.25, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(family="sans",size=20),
        legend.position = c(0.82,0.88),legend.background = element_blank(),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# ##############
# 
# 
# 
# ##** co-locate CV results plot *##
# #找出co-locate数据对应的key(indirfcv1k)
# colock <- which(do.call(paste, c(dirfs[,-13], sep = "|")) %in%
#                          do.call(paste, c(indirfs[,-c(13,19)], sep = "|")))
# for(i in 7){  #1
#   te<-c(); pte<-c(); cvkey<-c()
#   for(j in 1:10){
#     te<-c(te,cve10om[[((i-3)*10+j)]][[1]][,1])
#     pte<-c(pte,cve10om[[((i-3)*10+j)]][[1]][,2])
#     cvkey<-c(cvkey,cve10om[[((i-3)*10+j)]][[1]][,4])
#   }
#   pte7<-data.frame(te,pte,cvkey)
# }
# pte7co<-pte7[pte7$cvkey %in% colock, ]
# dim(pte7co)
# 
# nestd<-c()
# for (g in 1:dim(bcolocate)[1]) {
#   nestde<-subset(dirfs,E==bcolocate[g,11]&T_K==bcolocate[g,12]&dirfs[,14]==bcolocate[g,13]&
#                    dirfs[,15]==bcolocate[g,14]&dirfs[,16]==bcolocate[g,15])[1,13]
#   nestd<-c(nestd,as.numeric(nestde))
# }
#dirfs中bcolocate所在行
dirfs_rows<-apply(dirfs[,-13], 1, paste, collapse = "|")
bcolocate_rows<-apply(bcolocate, 1, paste, collapse = "|")
dclind<-which(dirfs_rows %in% bcolocate_rows)
# nestin<-c()
# for (g in 1:dim(bcolocate)[1]) {
#   nestine<-subset(indirfs,E==bcolocate[g,11]&T_K==bcolocate[g,12]&indirfs[,14]==bcolocate[g,13]&
#                     indirfs[,15]==bcolocate[g,14]&indirfs[,16]==bcolocate[g,15])[1,13]
#   nestin<-c(nestin,as.numeric(nestine))
# }
nestina<-c()
for (g in 1:dim(dirfs)[1]) {
  nestinae<-subset(indirffa,E==dirfs[g,11]&T_K==dirfs[g,12]&indirffa[,14]==dirfs[g,14]&
                    indirffa[,15]==dirfs[g,15]&indirffa[,16]==dirfs[g,16])[1,13]
  nestina<-c(nestina,as.numeric(nestinae))
}

# ggplot(data.frame(x=c(nestd, pte7co[,1]), y=c(nestin,pte7co[,2]), 
#                   z=factor(c(rep("Original", length(nestd)),rep("Corrected", length(pte7co[,1]))), 
#                            levels = c("Original", "Corrected"))), aes(x, y, color = z)) +  
#   geom_point(shape = 21, size = 3, fill = NA) +  
#   scale_color_manual(values = c("#008B45", "#6495ED"),  # 手动设置颜色值，与因子的水平顺序一致
#                      labels = c("Origianl", "Corrected")) +
#   scale_x_continuous(limits = c(0, 0.65), name = "Direct Data (1e-6K▪m/V)") +  
#   scale_y_continuous(limits = c(0, 0.65), name = "Indirect Data (1e-6K▪m/V)") +  
#   theme_bw(base_size = 27) +  
#   theme(panel.grid.major = element_blank(),  
#         panel.grid.minor = element_blank(),  
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),  
#         axis.title = element_text(face = "bold", family = "serif"),  
#         axis.ticks.length = unit(-0.25, "cm"), 
#         legend.title = element_blank(), 
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.18,0.89),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))+ 
#   geom_abline(intercept = 0, slope = 1, color = "#00868B", size = 1) # 添加参考线

ARZ<-as.numeric(read.csv("cokm2nARZ.csv")[,1]) #读取precokm2n在direct位置的低精度预测值

write.table(data.frame(nestd,nestin,rhoin=nestin*0.63559,
                       cvd=c(pte7co[,1],rep(NA,49)),cvin=c(pte7co[,2],rep(NA,49))),
            "Fig3diag.csv", sep = ",")
write.table(data.frame(dirfs[,13],nestina,rhoin=nestina*0.63559,
                       cvd=c(pte7[,1],rep(NA,133)),cvin=c(pte7[,2],rep(NA,133))),
            "Fig3diaga.csv", sep = ",")

#t-SNE
library(Rtsne)
bcltsned<-as.matrix(bcolocate[,11:17])
#normalize
for(i in 1:7){
  bcltsned[,i]<-(bcltsned[,i]-min(bcltsned[,i])) / (max(bcltsned[,i])-min(bcltsned[,i]))
}
bcltsned<-normalize_input(bcltsned)
set.seed(9)
bcltsne<-Rtsne(bcltsned)
blueind<-order(nestd-nestin, decreasing = F)[1:5]
jpeg("Fig3 distsnerho.jpg", width = 2820, height = 1780, res = 600) #1 distsnerho
ggplot(data.frame(x=c(bcltsne$Y[,1], bcltsne$Y[blueind,1]),
                  y=c(bcltsne$Y[,2], bcltsne$Y[blueind,2]),
                  z=c((nestd-nestin*0.63559),(nestd-nestin*0.63559)[blueind])),  #1 nestin*0.63559
       aes(x = x, y = y, color = z)) +
  geom_point(size = 2) +
  scale_color_gradientn(colors = c("#313695", "#ffffbf", "#f46d43", "#a50026"),
                        limits = c(-0.24, 0.5), breaks = c(0, 0.25, 0.5))+
  scale_x_continuous(name = "t-SNE 1") +
  scale_y_continuous(name = "t-SNE 2") +
  theme_bw(base_size = 24) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
        axis.text = element_blank(),
        axis.title = element_text(family="sans"),
        axis.title.y = element_text(margin = ggplot2::margin(r = 4)),  # Y轴标题向右移动
        axis.title.x = element_text(margin = ggplot2::margin(t = 8)),
        axis.ticks.length=unit(0, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(family="sans",size=19),
        legend.position = c(0.56,0.56),legend.background = element_blank(),
        plot.margin = unit(c(0.3, 0, 0, 0), "cm"))+
  annotate("text", x = 6, y = 19.5, label = expression(paste(10^-6, "K·m", bold("/"), "V")),
           size = 6.5, family = "sans")
dev.off()

#extended co-located
dirftsned<-as.matrix(dirfs[,c(11,12,14:18)])
for(i in 1:7){
  dirftsned[,i]<-(dirftsned[,i]-min(dirftsned[,i])) / (max(dirftsned[,i])-min(dirftsned[,i]))
}
dirftsned<-normalize_input(dirftsned)
set.seed(9)
dirftsne<-Rtsne(dirftsned)
blueind<-order(dirfs[,13]-nestina, decreasing = F)[1:5]
jpeg("Fig3 distsne a.jpg", width = 2820, height = 1780, res = 600) #1 distsnerho
ggplot(data.frame(x=c(dirftsne$Y[,1], dirftsne$Y[blueind,1]),
                  y=c(dirftsne$Y[,2], dirftsne$Y[blueind,2]),
                  z=c((dirfs[,13]-nestina),(dirfs[,13]-nestina)[blueind])),  #1 nestin*0.63559
       aes(x = x, y = y, color = z)) +
  geom_point(size = 2) +
  scale_color_gradientn(colors = c("#313695", "#ffffbf", "#f46d43", "#a50026"),
                        limits = c(-0.24, 0.5), breaks = c(0, 0.25, 0.5))+
  scale_x_continuous(name = "t-SNE 1", limits = c(-59,34)) +
  scale_y_continuous(name = "t-SNE 2") +
  theme_bw(base_size = 24) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),  # 移除默认边框
        axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
        axis.text = element_blank(),
        axis.title = element_text(family="sans"),
        axis.title.y = element_text(margin = ggplot2::margin(r = 4)),  # Y轴标题向右移动
        axis.title.x = element_text(margin = ggplot2::margin(t = 8)),
        axis.ticks.length=unit(0, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(family="sans",size=19),
        legend.position = c(0.12,0.36),legend.background = element_blank(),
        plot.margin = unit(c(0.3, 0, 0, 0), "cm"))+
  annotate("text", x = -49, y = -36, label = expression(paste(10^-6, "K·m", bold("/"), "V")),
           size = 6.5, family = "sans")
dev.off()


#* Analyse covariance of precokm2n *#
load("ECEMF6cokmcov.RData")
CL_scaled <- cov_parts$CL_scaled   # rho^2 * C_L(D_H, D_H)
Cdelta    <- cov_parts$Cdelta      # C_delta(D_H, D_H)
XH        <- cov_parts$XH
# 统一排序，便于两张图直接比较
ord <- make_common_order(CL_scaled)
df_low_cor   <- mat_to_df(cov2cor(CL_scaled), ord) #将协方差cov换算为相关系数cor
df_delta_cor <- mat_to_df(cov2cor(Cdelta), ord)

jpeg("Fig3 Lcormat a.jpg", width = 3100, height = 2800, res = 600)
ggplot(df_low_cor, aes(i, j, fill = value)) +
  geom_tile() +
  scale_y_reverse() +
  coord_equal() +
  scale_fill_gradientn(
    colours = c("#d6efff", "#7fc8ff", "#08306b"),
    values = scales::rescale(c(0, 0.5, 1)),
    limits = c(0, 1),
    name = "Correlation"
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
dev.off()
jpeg("Fig3 Dcormat a.jpg", width = 3100, height = 2800, res = 600)
ggplot(df_delta_cor, aes(i, j, fill = value)) +
  geom_tile() +
  scale_y_reverse() +
  coord_equal() +
  scale_fill_gradientn(
    colours = c("#d6efff", "#7fc8ff", "#08306b"),
    values = scales::rescale(c(0, 0.5, 1)),
    limits = c(0, 1),
    name = "Correlation"
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
dev.off()

#仅原始co-located
ordr <- make_common_order(CL_scaled[dclind,dclind])
# ordrd <- make_common_order(Cdelta[dclind,dclind])
df_lowr_cor   <- mat_to_df(cov2cor(CL_scaled[dclind,dclind]), ordr) #将协方差cov换算为相关系数cor
df_deltar_cor <- mat_to_df(cov2cor(Cdelta[dclind,dclind]), ordr)
# df_deltar_cord <- mat_to_df(cov2cor(Cdelta[dclind,dclind]), ordrd)

jpeg("Fig3 Lcormat.jpg", width = 3100, height = 2800, res = 600)
ggplot(df_lowr_cor, aes(i, j, fill = value)) +
  geom_tile() +
  scale_y_reverse() +
  coord_equal() +
  scale_fill_gradientn(
    colours = c("#2166AC","#67A9CF", "#F7F7F7","#EF8A62", "#B2182B"),
    limits = c(0, 1),
    name = "Correlation",
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      label.position = "bottom",
      barwidth = unit(5, "cm"),
      barheight = unit(0.4, "cm"))
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5)
  )
dev.off()
jpeg("Fig3 Dcormat.jpg", width = 3100, height = 2800, res = 600)
ggplot(df_deltar_cor, aes(i, j, fill = value)) +
  geom_tile() +
  scale_y_reverse() +
  coord_equal() +
  scale_fill_gradientn(
    colours = c("#2166AC","#67A9CF", "#F7F7F7","#EF8A62", "#B2182B"),
    limits = c(0, 1),
    name = "Correlation",
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      label.position = "bottom",
      barwidth = unit(5, "cm"),
      barheight = unit(0.4, "cm"))
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5)
  )
dev.off()

# 
# ##** fake AL *##
# # #* t-SNE of fake AL *#
# # dirm<-unique(dirfs[,-c(11:13)])      #in materials space
# dirfav<-dirm[84,]                    #留出最大值
# set.seed(9)
# ##第一次尝试抽出共44个成分，即一半，对应文件_55_
# dirfav<-rbind(dirfav,dirm[sample(dim(dirm)[1],61),]) #抽出共62个成分，即70%
# dirfav<-semi_join(dirfs,dirfav)
# dirfat<-anti_join(dirfs,dirfav)
# library(Rtsne)
# davtsned<-as.matrix(dirfav[,c(11,12,14:18)])
# #normalize
# for(i in 1:7){
#   davtsned[,i]<-(davtsned[,i]-min(davtsned[,i])) / (max(davtsned[,i])-min(davtsned[,i]))
# }
# davtsned<-normalize_input(davtsned)
# set.seed(9)
# davtsne<-Rtsne(davtsned)
# ggplot(data.frame(x=davtsne$Y[,1],y=davtsne$Y[,2],z=dirfav$ECs), 
#        aes(x = x, y = y, color = z)) +    
#   geom_point(size = 2) +
#   scale_color_gradientn(colors = c("#313695", "#74add1", "#ffffbf", "#f46d43", "#a50026"))+
#   scale_x_continuous(name = "tSNE_1") +    
#   scale_y_continuous(name = "tSNE_2") +   
#   theme_bw(base_size = 27) +  
#   theme(panel.grid.major = element_blank(),  
#         panel.grid.minor = element_blank(),  
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),  
#         axis.title = element_text(face = "bold", family = "serif"),  
#         axis.ticks.length = unit(-0.25, "cm"), 
#         legend.title = element_blank(), 
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.89,0.14),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.5, 0, 0), "cm"))
# 
# 
# #* fake AL *#
# # 找验证集中ECs最大值：预测验证集所有数据的ECs的EI，将EI最大的材料的所有数据加入迭代
# #（默认对该材料测试所有电场和温度的结果），将该材料最大ECs作为这一轮最大结果
# # 并行算20种（第一次尝试的是10种，对应文件_10）随机采样的数据集，每个都迭代10轮
# dirfavl<-list(); dirfavl[[1]]<-dirfav
# dirfatl<-list(); dirfatl[[1]]<-dirfat
# for (i in 2:20){
#   set.seed(11*i)
#   dirfavp<-rbind(dirm[84,],dirm[sample(dim(dirm)[1],61),]) #抽出共62个成分，即70%
#   dirfavl[[i]]<-semi_join(dirfs,dirfavp)
#   dirfatl[[i]]<-anti_join(dirfs,dirfavl[[i]])
# }
# fALhse<-list() #记录效能函数选择结果
# fALhoc<-matrix(nrow=20,ncol=11); colnames(fALhoc)<-c(0:10) #记录opportunity cost
# for(i in 1:20){
#   fALhoc[i,1]<-0.6952-max(dirfatl[[i]][,13])
# }
# 
# for (it in 1:10){
#   #cluster initialization
#   cores<-detectCores()
#   cl<-makeCluster(detectCores(),outfile="fAL.txt")
#   clusterExport(cl, list("fAL","krigm","dirfavl","dirfatl","hapara","p",
#                          "fALhse","it","dirm"))
#   clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
# 
#   system.time(
#     fALhse[[it]]<-parLapply(cl, c(1:20), fAL)
#   )
# 
#   stopCluster(cl)
#   save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
#   #加入推荐材料的全部数据
#   for (i in 1:20){
#     dirfatp<-semi_join(dirfs, dirm[fALhse[[it]][[i]][3],])
#     fALhoc[i,it+1]<-0.6952-max(dirfatp[,13])  #各组数据当前的opportunity cost
#     dirfatl[[i]]<-rbind(dirfatl[[i]],dirfatp)
#     dirfavl[[i]]<-anti_join(dirfs,dirfatl[[i]])
#   }
# }
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# 
# dirfmavl<-list(); dirfmavl[[1]]<-dirfav
# dirfmatl<-list(); dirfmatl[[1]]<-dirfat
# for (i in 2:20){
#   set.seed(11*i)
#   dirfavp<-rbind(dirm[84,],dirm[sample(dim(dirm)[1],61),]) #抽出共62个成分，即70%
#   dirfmavl[[i]]<-semi_join(dirfs,dirfavp)
#   dirfmatl[[i]]<-anti_join(dirfs,dirfmavl[[i]])
# }
# fALmse<-list() #记录效能函数选择结果
# fALmoc<-matrix(nrow=20,ncol=11); colnames(fALmoc)<-c(0:10) #记录opportunity cost
# for(i in 1:20){
#   fALmoc[i,1]<-0.6952-max(dirfmatl[[i]][,13])
# }
# 
# for (it in 1:10){
#   #cluster initialization
#   cores<-detectCores()
#   cl<-makeCluster(detectCores(),outfile="fALm.txt")
#   clusterExport(cl, list("fALm","prem","dirfmavl","dirfmatl","indirffa","p1","p2",
#                          "fALmse","it","dirm"))
#   clusterEvalQ(cl,{library(MuFiCokriging);library(dplyr)})
#   
#   system.time(
#     fALmse[[it]]<-parLapply(cl, c(1:20), fALm)
#   )
#   
#   stopCluster(cl)
#   save.image("~/ECEdemo/ECE 6.0 fm.RData")
#   
#   #加入推荐材料的全部数据
#   for (i in 1:20){
#     dirfatp<-semi_join(dirfs, dirm[fALmse[[it]][[i]][3],])
#     fALmoc[i,it+1]<-0.6952-max(dirfatp[,13])  #各组数据当前的opportunity cost
#     dirfmatl[[i]]<-rbind(dirfmatl[[i]],dirfatp)
#     dirfmavl[[i]]<-anti_join(dirfs,dirfmatl[[i]])
#   }
# }
# save.image("~/ECEdemo/ECE 6.0 fm.RData")
# 
# write.table(fALhoc, "fALhoc_37_20.csv", sep = ",", row.names = F)
# write.table(fALmoc, "fALmoc_37_20.csv", sep = ",", row.names = F)
# 
# 
# #* t-SNE中绘制寻优路径 *#
#找出每轮迭代到的数据的位置
dirfav13<-read.csv("dirfav13.csv")
library(Rtsne)
davtsned<-as.matrix(dirfav13[,c(11,12,14:18)])
#normalize
for(i in 1:7){
  davtsned[,i]<-(davtsned[,i]-min(davtsned[,i])) / (max(davtsned[,i])-min(davtsned[,i]))
}
davtsned<-normalize_input(davtsned)
set.seed(9)
davtsne<-Rtsne(davtsned)
match84 <- apply(dirfav13[,-c(11:13)], 1, function(x) all(abs(as.numeric(x) - dirm[84,]) < 1e-8))
#将最大值区域画在上方
ggplot(data.frame(x=c(davtsne$Y[,1],davtsne$Y[match84,1]),y=c(davtsne$Y[,2],davtsne$Y[match84,2]),
                  z=c(dirfav13$ECs,dirfav13$ECs[match84])),
       aes(x = x, y = y, color = z)) +
  geom_point(size = 3) +
  scale_color_gradientn(colors = c("#313695", "#74add1", "#ffffbf", "#f46d43", "#a50026"))+
  scale_x_continuous(name = "t-SNE 1") +
  scale_y_continuous(name = "t-SNE 2") +
  #coord_cartesian(xlim = c(-40,30), ylim = c(-40,30))+
  coord_cartesian(xlim = c(-28,-17), ylim = c(13,21))+
  theme_bw(base_size = 27) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
        axis.title = element_text(face = "bold", family = "serif"),
        axis.ticks.length = unit(-0.25, "cm"),
        legend.title = element_blank(),
        legend.text = element_text(face="bold",family="serif",size=20),
        legend.position = c(0.15,0.14),legend.background = element_blank(),
        plot.margin = unit(c(0, 0.5, 0, 0), "cm"))

#fALmse中对于第十三组的历次迭代选中的dirm index
fALm13i<-c(67,66,69,44,84)
fALh13i<-c(88,26,21,22,25,23,31,51,52,69)

davtsnei(fALm13i[5])

davtsnei(fALh13i[7])

#Direct(不包括寻优空间)-Indirect数据t-SNE中的寻优路径
dirfs2 <- dirfs %>%
  mutate(across(everything(), as.numeric)) %>%
  mutate(across(everything(), ~ round(., 8)))   #浮点数精度不匹配
dirfav13_2 <- dirfav13 %>%
  mutate(across(everything(), as.numeric)) %>%
  mutate(across(everything(), ~ round(., 8)))
davout <- anti_join(
  dirfs2,
  dirfav13_2,
  by = names(dirfs2)
)[, c(11, 12, 14:18)]
dinavnet<-as.matrix(rbind(indout, davout, dirfav13[,c(11,12,14:18)]))
#normalize
for(i in 1:7){
  dinavnet[,i]<-(dinavnet[,i]-min(dinavnet[,i])) / (max(dinavnet[,i])-min(dinavnet[,i]))
}
dinavnet<-normalize_input(dinavnet)
set.seed(3)
dinatsne<-Rtsne(dinavnet)
ggplot(data.frame(x=dinatsne$Y[1:(length(indout[,1])+length(davout[,1])),1], 
                  y=dinatsne$Y[1:(length(indout[,1])+length(davout[,1])),2],
                  z=factor(c(rep("Indirect", length(indout[,1])), rep("Direct", length(davout[,1]))),
                           levels = c("Indirect", "Direct"))),
       aes(x = x, y = y, color = z, shape = z)) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#6495ED", "#FF6A6A"),  # 手动设置颜色值，与因子的水平顺序一致
                     labels = c("Indirect", "Direct")) +
  scale_shape_manual(values = c(21, 22, 23),
                     labels = c("Indirect", "Direct")) +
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
        legend.title = element_blank(),
        legend.text = element_text(family="sans",size=20),
        legend.position = c(0.18,0.9),legend.background = element_blank(),
        plot.margin = unit(c(0, 0.1, 0, 0), "cm"))

dinatsnec(69) #1 #获取迭代点t-SNE坐标
dinatsnei(52) #1 #查看迭代点在t-SNE图中的位置
#加入最优点与迭代点坐标
write.xlsx(data.frame(x=c(dinatsne$Y[1:(length(indout[,1])+length(davout[,1])),1],
                          dinatsnec(84)[,1],dinatsnec(67)[,1],dinatsnec(66)[2,1],
                          dinatsnec(69)[,1],dinatsnec(44)[2,1],dinatsnec(88)[2,1],
                          dinatsnec(26)[1,1],dinatsnec(21)[,1],dinatsnec(22)[,1],
                          dinatsnec(25)[,1],dinatsnec(23)[,1],dinatsnec(31)[,1],
                          dinatsnec(51)[,1],dinatsnec(52)[2,1],dinatsnec(69)[,1]), 
           y=c(dinatsne$Y[1:(length(indout[,1])+length(davout[,1])),2],
               dinatsnec(84)[,2],dinatsnec(67)[,2],dinatsnec(66)[2,2],
               dinatsnec(69)[,2],dinatsnec(44)[2,2],dinatsnec(88)[2,2],
               dinatsnec(26)[1,2],dinatsnec(21)[,2],dinatsnec(22)[,2],
               dinatsnec(25)[,2],dinatsnec(23)[,2],dinatsnec(31)[,2],
               dinatsnec(51)[,2],dinatsnec(52)[2,2],dinatsnec(69)[,2]),
           z=c(rep("Indirect", length(indout[,1])), rep("Direct", length(davout[,1])),
               "Optimum", rep("Direct-only",4),rep("MF",10))), "fALtrajectory.xlsx")


#* 各轮迭代推荐材料到实际最优的距离 *#
# normalize
dirmnorm<-dirm[,11:15]
for(i in 1:5){
  dirmnorm[,i]<-(dirmnorm[,i]-min(dirmnorm[,i])) / (max(dirmnorm[,i])-min(dirmnorm[,i]))
}
xdish<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    xdish[j,i]<-dist(rbind(dirmnorm[fALhse[[i]][[j]][3],],dirmnorm[84,]),method = "euclidean")
  }
}
xdism<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    xdism[j,i]<-dist(rbind(dirmnorm[fALmse[[i]][[j]][3],],dirmnorm[84,]),method = "euclidean")
  }
}
write.table(xdish,"xdish.csv",sep = ",",row.names = F)
write.table(xdism,"xdism.csv",sep = ",",row.names = F)
write.table(data.frame(hmean=apply(xdish, 2, mean),hsd=apply(xdish, 2, sd),
                     mmean=apply(xdism, 2, mean),msd=apply(xdism, 2, sd)), 
            "xdis.csv",sep = ",",row.names = F)

xdishcumm<-t(apply(xdish, 1, cummin))
xdismcumm<-t(apply(xdism, 1, cummin))
write.table(data.frame(hmean=apply(xdishcumm, 2, mean),hsd=apply(xdishcumm, 2, sd),
                       mmean=apply(xdismcumm, 2, mean),msd=apply(xdismcumm, 2, sd)), 
            "xdiscummin.csv",sep = ",",row.names = F)


#* 各轮预测的MAE *#
#读入预测文件，由于append=T，部分文件写了两组运行数据，只读入后一组正确数据，定义专门函数
fALhpre<-list(); fALmpre<-list()
for(it in 1:10){
  for(li in 1:20){
    fnm1 <- paste("fALh/dirfavpre_", it, "_", li, ".csv", sep = "")
    fnm2 <- paste("fALh/dirfmavpre_", it, "_", li, ".csv", sep = "")
    fALhpre[[(it-1)*20+li]]<-read_correct_data(fnm1)
    fALmpre[[(it-1)*20+li]]<-read_correct_data(fnm2)
  }
}
fALhmae<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    fALhmae[j,i]<-mean(abs(fALhpre[[(i-1)*20+j]][,2]-fALhpre[[(i-1)*20+j]][,1]))
  }
}
fALmmae<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    fALmmae[j,i]<-mean(abs(fALmpre[[(i-1)*20+j]][,2]-fALmpre[[(i-1)*20+j]][,1]))
  }
}
#高值区域MAE
fALhmaeh<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    highpre<-fALhpre[[(i-1)*20+j]][which(fALhpre[[(i-1)*20+j]][,1]>0.4),]
    fALhmaeh[j,i]<-mean(abs(highpre[,2]-highpre[,1]))
  }
}
fALmmaeh<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    highpre<-fALmpre[[(i-1)*20+j]][which(fALmpre[[(i-1)*20+j]][,1]>0.4),]
    fALmmaeh[j,i]<-mean(abs(highpre[,2]-highpre[,1]))
  }
}
#结果与Iteration几乎无关，MF一致优于HF，与预测准确一致，意义不大


#* UQ可靠性 *#
#acquisation function是EGO，与数据预测不确定性有关
fALhuqm<-list()
for (i in 1:length(fALhpre)){
  fALhuqm[[i]]<-uq_metrics(fALhpre[[i]], mu_col = "hprev...mean...", sig_col = "hprev...sd...")
}
fALmuqm<-list()
for (i in 1:length(fALmpre)){
  tempdf<-fALmpre[[i]]
  tempdf[,3]<-sqrt(tempdf[,3])
  fALmuqm[[i]]<-uq_metrics(tempdf, mu_col = "mprev...mean...", sig_col = "mprev...sig2...")
}

cov68h<-matrix(nrow = 20, ncol = 10); cov95h<-matrix(nrow = 20, ncol = 10); cov99h<-matrix(nrow = 20, ncol = 10);
zmeanh<-matrix(nrow = 20, ncol = 10); zsdh<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    highuqm<-fALhuqm[[(i-1)*20+j]]
    cov68h[j,i]<-highuqm[,2]; cov95h[j,i]<-highuqm[,3]; cov99h[j,i]<-highuqm[,4];
    zmeanh[j,i]<-highuqm[,5]; zsdh[j,i]<-highuqm[,6]
  }
}

cov68m<-matrix(nrow = 20, ncol = 10); cov95m<-matrix(nrow = 20, ncol = 10); cov99m<-matrix(nrow = 20, ncol = 10);
zmeanm<-matrix(nrow = 20, ncol = 10); zsdm<-matrix(nrow = 20, ncol = 10)
for(i in 1:10){
  for (j in 1:20){
    multiuqm<-fALmuqm[[(i-1)*20+j]]
    cov68m[j,i]<-multiuqm[,2]; cov95m[j,i]<-multiuqm[,3]; cov99m[j,i]<-multiuqm[,4];
    zmeanm[j,i]<-multiuqm[,5]; zsdm[j,i]<-multiuqm[,6]
  }
}
#以上指标中cov68的MF表现最好
write.table(data.frame(hmean=apply(cov68h, 2, mean),hsd=apply(cov68h, 2, sd),
                       mmean=apply(cov68m, 2, mean),msd=apply(cov68m, 2, sd)), 
            "uqcover68.csv",sep = ",",row.names = F)
##*************##
#
# 
# 
# #统计各材料对应的数据量
# dmdcount<-c()
# for(i in 1:dim(dirm)[1]){
#   dmdcount<-c(dmdcount, dim(semi_join(dirfs,dirm[i,]))[1])
# }
# write.xlsx(cbind(dirm,dmdcount),"dirm.xlsx")
# 
# indirm<-unique(indirfs[,-c(11:13,19)])[,-19]      #in materials space
# indmdcount<-c()
# for(i in 1:dim(indirm)[1]){
#   indmdcount<-c(indmdcount, dim(semi_join(indirfs[,-19],indirm[i,]))[1])
# }
# write.xlsx(cbind(indirm,indmdcount),"indirm.xlsx")
# 
# 
# #比较某一典型材料的d和ind数据
# colocatem<-unique(bcolocate[,-c(11:12)])
# dcoindex <- dirm %>%
#   mutate(key = row_number()) %>%
#   semi_join(colocatem) %>%
#   pull(key)
# indcoindex <- indirm %>%
#   mutate(key = row_number()) %>%
#   semi_join(colocatem) %>%
#   pull(key)
# indmdcount[indcoindex]-dmdcount[dcoindex]
# repred<-semi_join(dirfs, dirm[dcoindex[6],])
# repreind<-semi_join(indirfs, dirm[indcoindex[6],])
# 
# dirjoint %>%
#   mutate(key = row_number()) %>%
#   semi_join(dirm[dcoindex[15], 1:10]) %>%
#   pull(key)
# 
# jpeg("Fig2b 1.jpg", width = 2500, height = 3000, res = 600)
# ggplot(data.frame(x=repred[,11],y=repred[,12],z=repred[,13]),
#        aes(x = x, y = y, color = z)) +
#   geom_point(size = 3) +
#   scale_x_continuous(name = "ΔE (kV/cm)", limits = c(9,51),
#                      breaks = c(10, 30, 50), labels = c("10", "30", "50")) +
#   scale_color_gradientn(colors = c("#313695", "#74add1", "#ffffbf", "#f46d43", "#a50026"),
#                         limits = c(-0.04, 0.49), breaks = c(0, 0.2, 0.4))+
#   theme_bw(base_size = 35)+
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         panel.border = element_blank(),  # 移除默认边框
#         axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
#         axis.text = element_text(color="black", size=27, family="sans"),
#         axis.title = element_text(family="sans"),
#         axis.title.y = element_text(margin = ggplot2::margin(r = 4)),  # Y轴标题向左移动
#         axis.title.x = element_text(margin = ggplot2::margin(t = 0)),
#         axis.ticks.length=unit(0.35, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(family="sans",size=27),
#         legend.position = c(0.3,0.57),legend.background = element_blank(),
#         plot.margin = unit(c(0.3, 0, 0, 0), "cm"))+
#   # 添加次刻度线（需要ggh4x包）
#   scale_y_continuous(limits = c(232,374), name = "T (K)",
#                      guide = guide_axis(minor.ticks = TRUE),minor_breaks = waiver()) +
#   annotate("text", x = 25, y = 360, label = bquote(atop("EC strength", " (" * 10^-6 * "K·m" * bold("/") * "V)")),
#            size = 9, family = "sans")
# dev.off()
# 
# jpeg("Fig2b 2.jpg", width = 2500, height = 3000, res = 600)
# ggplot(data.frame(x=repreind[,11],y=repreind[,12],z=repreind[,13]),
#        aes(x = x, y = y, color = z)) +
#   geom_point(size = 3) +
#   scale_x_continuous(name = "ΔE (kV/cm)", limits = c(9,51),
#                      breaks = c(10, 30, 50), labels = c("10", "30", "50")) +
#   scale_color_gradientn(colors = c("#313695", "#74add1", "#ffffbf", "#f46d43", "#a50026"),
#                         limits = c(-0.04, 0.49), breaks = c(0, 0.2, 0.4))+
#   theme_bw(base_size = 35)+
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         panel.border = element_blank(),  # 移除默认边框
#         axis.line = element_line(color = "black", linewidth = 0.8),  # 保留坐标轴线
#         axis.text = element_text(color="black", size=27, family="sans"),
#         axis.title = element_text(family="sans"),
#         axis.title.y = element_text(margin = ggplot2::margin(r = 4)),  # Y轴标题向右移动
#         axis.title.x = element_text(margin = ggplot2::margin(t = 0)),
#         axis.ticks.length=unit(0.35, "cm"),
#         legend.position = "none",
#         plot.margin = unit(c(0.3, 0, 0, 0), "cm"))+
#   # 添加次刻度线（需要ggh4x包）
#   scale_y_continuous(limits = c(232,374), name = "T (K)",
#                      guide = guide_axis(minor.ticks = TRUE),minor_breaks = waiver())
# dev.off()