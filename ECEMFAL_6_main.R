# 基于ECEMFK_6_fm中prekm与precokm2n模型
# 进行主动学习迭代-70℃大电卡宽温域中高熵陶瓷
# #进行主动学习迭代室温大电卡高熵陶瓷
# * "#" for PC, others for HCP

# setwd("F:/机器学习/Multi-fidelity/ECE demo")
# load("ECE 6.0 AL.RData")

setwd("~/ECEdemo")
load("~/ECEdemo/ECE 6.0 AL.RData")

library(readxl)
# library(plotly)        #for 3D visualization
library(dplyr)         #for data.frame operation
library(MuFiCokriging)
# library(ggplot2)
library(parallel)  #for parallel computation

#运行相应的function集合
source("ECEMFK_6_function.R")


##** data 3 and model 4 **##
# #* 在原数据基础上加入之前测的数据 *#
# #add newly synthesised samples
btovssn <- read_excel("selected VS.xlsx", sheet = "Sheet1")[,-c(1,12,15,16)]
btovssn <- rbind(btovssn,read_excel("selected VS 2.xlsx", sheet = "Sheet1")[,-1])
btovssn <- rbind(btovssn,read_excel("selected VS 3.xlsx", sheet = "Sheet1")[,-c(1,14,15)])
btovssn[,"sTdt"]<-rep(483.333,dim(btovssn)[1])
btovssn[,"sTmt"]<-rep(0.277778,dim(btovssn)[1])
btovssn[,"cTdt"]<-rep(433.333,dim(btovssn)[1])
btovssn[c(244:280),"sTdt"]<-rep(466.667,37);btovssn[c(244:280),"sTmt"]<-rep(0.222222,37)
btovssn[c(244:280),"cTdt"]<-rep(416.667,37)
btovssn <- rbind(btovssn,read_excel("selected VS Iter1.xlsx", sheet = "Sheet1")[,-1])
btovssn <- rbind(btovssn,read_excel("selected VS Iter2.xlsx", sheet = "Sheet1")[,-1])
btovssn <- rbind(btovssn,read_excel("selected VS Iter3.xlsx", sheet = "Sheet2")[,-1])
btovssn[,"Mn2"]<-rep(0,dim(btovssn)[1])
btovssn[,"Fe3"]<-rep(0,dim(btovssn)[1])
btovssn[,"Cu2"]<-rep(0,dim(btovssn)[1])
btovssn<-fn.data.features(btovssn)
btovssn<-cbind(btovssn[,c(1:10,13:18)],btovssn[,c("NCT", "tau")])
btovssn<-btovssn[,c(1:7,14:16,8:10,17,11,12,18,13)]
# 
# dirfs<-dirfs[1:1421,]   #避免重复导入
# # dirfs分为km与cokm两类
# # Kriging迭代数据集，自Iter2开始每一轮co-kriging推荐的(EGO)数据排除
# kdirfs<-rbind(dirfs[1:1421,],btovssn[c(1:366,402:435,470:502),1:18])       #1
# # Co-kriging迭代数据集，自Iter2开始每一轮kriging推荐的(EGO)数据排除
# dirfs<-rbind(dirfs[1:1421,],btovssn[c(1:401,436:469),1:18])   #1
# kdirfs$ECs<-round(kdirfs$ECs,4); dirfs$ECs<-round(dirfs$ECs,4)
# #* ******** *#
# 
# 
# #* generate fake data *#
# uncolocate<-anti_join(dirfs,indirfs[,-19],by=colnames(dirfs)[-13])
# 
# #模型预测有随机性，取平均值
# cl<-makeCluster(detectCores(),outfile="gendata.txt")
# clusterExport(cl, list("krigm","p","indirfs","uncolocate"))
# clusterEvalQ(cl,{library(MuFiCokriging)})
# 
# system.time(
#   gendat<-parLapply(cl, c(3:6), fn.gendata.o)
# )
# 
# stopCluster(cl)
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# indirffa<-fn.gen.aug(gendat)
# 
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# prekm<-krigm(kdirfs[,11:18], hapara[1], p, hapara[2], 567)
# precokm<-prem(dirfs[,11:18], indirffa[,11:18], mapara[1], mapara[2],
#                               p1, p2, 1e-10, 1e-3, 5)
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# ##**************##
# 
# 
# 
# ##** Prediction and selection 4 **##
# btovs1<-read.csv("ECE-VS 2.csv")[,-1]
# btovs1<-rbind(btovs1,btovs1);btovs1[,"cTdt"]<-c(rep(433.333,dim(btovs1)[1]/2),rep(416.667,dim(btovs1)[1]/2))
# btovs1<-rbind(btovs1,btovs1);btovs1[,"sTdt"]<-c(rep(483.333,dim(btovs1)[1]/2),rep(466.667,dim(btovs1)[1]/2))
# btovs1[,"sTmt"]<-c(rep(0.277778,dim(btovs1)[1]/2),rep(0.222222,dim(btovs1)[1]/2))
# btovs1[,"T_K"]<-rep(203,dim(btovs1)[1])
# btovs1[,"E"]<-rep(20,dim(btovs1)[1])
# 
# #分多批算减小内存
# # ! change dataframe name at function file first #
# prevsall<-list()
# for(i in 1:5){                 #1 迭代修改
#   cl<-makeCluster(detectCores(),outfile="mprevs.txt")
#   clusterExport(cl, list("btovs1","precokm"))
#   clusterEvalQ(cl,{library(MuFiCokriging)})
# 
#   system.time(
#     prevsall[[i]]<-parLapply(cl, c(((i-1)*35+1):(35*i)), mprevs)
#   )
# 
#   stopCluster(cl)
#   gc()
# }
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# prevsallc<-prevsall[[1]][[1]]
# for(i in 1:5){
#   for(j in 1:35)
#     prevsallc<-rbind(prevsallc,prevsall[[i]][[j]])
# }
# prevsallc<-prevsallc[-c(1:10000),]
# gc()
# prevsr_la<-predict(precokm[[2]], newdata = btovs1[1750001:1788328, c(15,14,10,12,13,8,11)], type = "SK")
# #newdata的列顺序需与训练数据同
# gc()
# prevsallc<-rbind(prevsallc, cbind(c(1750001:1788328), prevsr_la[["mean"]], prevsr_la[["sig2"]]))
# prevsallc[,2]<-round(prevsallc[,2],digits = 5); prevsallc[,3]<-round(prevsallc[,3],digits = 5)
# gc()
# 
# write.table(prevsallc, "mprevsall4.csv", sep = ",", row.names = F)   #1 迭代修改
# 
# rm(prevsallc); rm(prevsall); rm(prevsr_la)
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# #cluster initialization
# cores<-detectCores()
# cl<-makeCluster(cores,outfile="hprevs.txt")
# clusterExport(cl, list("btovs1","prekm"))
# clusterEvalQ(cl,{library(MuFiCokriging)})
# 
# system.time(
#   hprevsall<-parLapply(cl, c(1:178), hprevs)
# )
# 
# stopCluster(cl)
# 
# hprevsallc<-hprevsall[[1]]
# for(i in 2:length(hprevsall)){
#   hprevsallc<-rbind(hprevsallc,hprevsall[[i]])
# }
# gc()
# hprevsr_la<-predict(prekm, newdata = btovs1[1780001:1788328, c(15,14,10,12,13,8,11)], type = "SK")
# #newdata的列顺序需与训练数据同
# gc()
# hprevsallc<-rbind(hprevsallc, cbind(c(1780001:1788328), hprevsr_la[["mean"]], hprevsr_la[["sd"]]))
# gc()
# hprevsallc[,2]<-round(hprevsallc[,2],digits = 5); hprevsallc[,3]<-round(hprevsallc[,3],digits = 5)
# gc()
# 
# write.table(hprevsallc, "hprevsall4.csv", sep = ",", row.names = F)   #1 迭代修改
# 
# rm(hprevsallc); rm(hprevsall); rm(hprevsr_la)
# 
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# # 按ECs效能函数初筛较大的
# mprevsall2<-read.csv("mprevsall4.csv")            #1  迭代修改
# # mprevsall2[,"mpvsucb"]<-mprevsall2$V2+0.1*sqrt(mprevsall2$V3)  #计算很快  #3 尝试不用UCB
# ze<-(mprevsall2$V2-max(mprevsall2$V2))/mprevsall2$V3
# mprevsall2[,"mpvsego"]<-mprevsall2$V3*(dnorm(ze)+ze*pnorm(ze))
# rm(ze)
# gc()
# 
# hprevsall2<-read.csv("hprevsall4.csv")            #1  迭代修改
# # hprevsall2[,"hpvsucb"]<-hprevsall2$V2+0.1*hprevsall2$V3
# ze<-(hprevsall2$V2-max(hprevsall2$V2))/hprevsall2$V3
# hprevsall2[,"hpvsego"]<-hprevsall2$V3*(dnorm(ze)+ze*pnorm(ze))
# rm(ze)
# gc()
# 
# ecssind<-which((mprevsall2$mpvsego>as.numeric(quantile(mprevsall2$mpvsego, probs = 0.75)))
#                |(hprevsall2$hpvsego>as.numeric(quantile(hprevsall2$hpvsego, probs = 0.75))))
# # ecssind<-which((mprevsall2$mpvsucb>as.numeric(quantile(mprevsall2$mpvsucb, probs = 0.75)))
# #                |(mprevsall2$mpvsego>as.numeric(quantile(mprevsall2$mpvsego, probs = 0.75)))
# #                |(hprevsall2$hpvsucb>as.numeric(quantile(hprevsall2$hpvsucb, probs = 0.75)))
# #                |(hprevsall2$hpvsego>as.numeric(quantile(hprevsall2$hpvsego, probs = 0.75))))
# rm(mprevsall2);rm(hprevsall2)
# gc()
# 
# btovs1ss<-btovs1[ecssind,1:13]
# btovs1ssm<-btovs1ss   #仅材料（成分工艺）
# btovs1ss<-rbind(btovs1ss,btovs1ss,btovs1ss,btovs1ss,btovs1ss)
# btovs1ss[,"T_K"]<-rep(c(123,163,243,283,323),each=dim(btovs1ss)[1]/5)
# btovs1ss[,"E"]<-rep(20,dim(btovs1ss)[1])
# rm(btovs1);gc()
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# # 分多批算减小内存，循环重复
# # ! change dataframe name at function file first #
# prevsss<-list()
# for(i in 1:14){                 #1 迭代修改
#   cl<-makeCluster(detectCores(),outfile="mprevs.txt")
#   clusterExport(cl, list("btovs1ss","precokm"))
#   clusterEvalQ(cl,{library(MuFiCokriging)})
# 
#   system.time(
#     prevsss[[i]]<-parLapply(cl, c(((i-1)*25+1):(25*i)), mprevs)
#   )
# 
#   stopCluster(cl)
#   gc()
# }
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# prevsr_la<-predict(precokm[[2]], newdata = btovs1ss[3500001:3512835, c(15,14,10,12,13,8,11)], type = "SK")  #1 迭代修改
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# gc()
# 
# prevsssc<-prevsss[[1]][[1]]
# for(i in 1:14){
#   for(j in 1:25)
#   prevsssc<-rbind(prevsssc,prevsss[[i]][[j]])
# }
# prevsssc<-prevsssc[-c(1:10000),]
# gc()
# 
# prevsssc<-rbind(prevsssc, cbind(c(3500001:3512835), prevsr_la[["mean"]], prevsr_la[["sig2"]]))
# prevsssc[,2]<-round(prevsssc[,2],digits = 5); prevsssc[,3]<-round(prevsssc[,3],digits = 5)
# gc()
# 
# prevsssc<-rbind(prevsssc[1:1405134,], read.csv("mprevsall4.csv")[ecssind,],
#                 prevsssc[1405135:3512835,])  #加入-70℃预测数据    #1 迭代修改，数量与文件名
# 
# write.table(prevsssc, "mprevsss4.csv", sep = ",", row.names = F)    #1  迭代修改
# 
# rm(prevsssc)
# rm(prevsss); rm(prevsr_la)
# 
# 
# cl<-makeCluster(detectCores(),outfile="hprevs.txt")
# clusterExport(cl, list("btovs1ss","prekm"))
# clusterEvalQ(cl,{library(MuFiCokriging)})
# 
# system.time(
#   hprevsss<-parLapply(cl, c(1:350), hprevs)        #1 迭代修改
# )
# 
# stopCluster(cl)
# 
# hprevsssc<-hprevsss[[1]]
# for(i in 2:length(hprevsss)){
#   hprevsssc<-rbind(hprevsssc,hprevsss[[i]])
# }
# gc()
# hprevsr_la<-predict(prekm, newdata = btovs1ss[3500001:3512835, c(15,14,10,12,13,8,11)], type = "SK")
# gc()
# hprevsssc<-rbind(hprevsssc, cbind(c(3500001:3512835), hprevsr_la[["mean"]], hprevsr_la[["sd"]]))
# gc()
# hprevsssc[,2]<-round(hprevsssc[,2],digits = 5); hprevsssc[,3]<-round(hprevsssc[,3],digits = 5)
# gc()
# 
# hprevsssc<-rbind(hprevsssc[1:1405134,], read.csv("hprevsall4.csv")[ecssind,],
#                  hprevsssc[1405135:3512835,])          #1 迭代修改，数量与文件名
# 
# write.table(hprevsssc, "hprevsss4.csv", sep = ",", row.names = F)    #1 迭代修改
# 
# rm(hprevsssc); rm(hprevsss); rm(hprevsr_la)
# 
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# #按温域初筛，最大相邻>0.8
# mprevsss<-read.csv("mprevsss4.csv")          #1 迭代修改
# 
# # ! change number at function file first #
# cl<-makeCluster(detectCores(),outfile="mprews.txt")
# clusterExport(cl, list("mprevsss"))
# 
# system.time(
#   mwsind<-parLapply(cl, c(1:702567), mprews)    #1 迭代修改，数量
# )
# 
# stopCluster(cl); gc()
# 
# mwsind<-Filter(Negate(is.null), mwsind)
# mwsindr<-c()
# for(i in 1:length(mwsind)){
#   mwsindr<-c(mwsindr,mwsind[[i]])
# }
# rm(mwsind)
# 
# hprevsss<-read.csv("hprevsss4.csv")           #1 迭代修改
# 
# # ! change number at function file first #
# cl<-makeCluster(detectCores(),outfile="hprews.txt")
# clusterExport(cl, list("hprevsss"))
# 
# system.time(
#   hwsind<-parLapply(cl, c(1:702567), hprews)       #1 迭代修改，数量
# )
# 
# stopCluster(cl); gc()
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# hwsind<-Filter(Negate(is.null), hwsind)
# # hwsind过多
# hwsindr<-c()
# for(i in 1:length(hwsind)){
#   hwsindr<-c(hwsindr,hwsind[[i]])
# }
# rm(hwsind)
# 
# wsindr<-union(mwsindr,hwsindr)
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# #检查温域筛出的成分是否包含ECs预测最大值
# max(mprevsss[1405135:2107701,2]); max(mprevsss[1405135:2107701,2][wsindr])  #1 迭代修改，数量
# max(hprevsss[1405135:2107701,2]); max(hprevsss[1405135:2107701,2][wsindr])  #1 迭代修改，数量
# 
# rm(mprevsss); rm(hprevsss)
# 
# #预测筛选出的材料全温域ECs
# btovs1ws<-btovs1ssm[wsindr,1:13]
# btovs1wsm<-btovs1ws   #仅材料（成分工艺）
# btovs1ws<-rbind(btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,
#                 btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,
#                 btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,
#                 btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,
#                 btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,
#                 btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws,btovs1ws)
# btovs1ws[,"T_K"]<-rep(c(123,128,133,138,143,148,153,158,163,168,173,178,183,188,
#                         193,198,203,208,213,218,223,228,233,238,243,248,253,258,
#                         263,268,273,278,283,288,293,298,303,308,313,318,323),each=dim(btovs1ws)[1]/41)
# btovs1ws[,"E"]<-rep(20,dim(btovs1ws)[1])
# rm(btovs1ss);gc()
# 
# 分多批算减小内存，循环重复
# ! change dataframe name at function file first #
prevsws<-list()
for(i in 1:2){                         #1 迭代修改数量
  cl<-makeCluster(detectCores(),outfile="mprevs.txt")
  clusterExport(cl, list("btovs1ws","precokm"))
  clusterEvalQ(cl,{library(MuFiCokriging)})

  system.time(
    prevsws[[i]]<-parLapply(cl, c(((i-1)*26+1):(26*i)), mprevs)
  )

  stopCluster(cl)
  gc()
}
save.image("~/ECEdemo/ECE 6.0 AL.RData")

# cl<-makeCluster(detectCores(),outfile="mprevs.txt")
# clusterExport(cl, list("btovs1ws","precokm"))
# clusterEvalQ(cl,{library(MuFiCokriging)})
#
# system.time(
#   prevsws[[19]]<-parLapply(cl, c(361:366), mprevs)        #1 迭代修改数量
# )
#
# stopCluster(cl)
# gc()
# save.image("~/ECEdemo/ECE 6.0 AL.RData")

prevsr_la<-predict(precokm[[2]], newdata = btovs1ws[520001:521807, c(15,14,10,12,13,8,11)], type = "SK")   #1 迭代修改数量
save.image("~/ECEdemo/ECE 6.0 AL.RData")
gc()

prevswsc<-prevsws[[1]][[1]]
for(i in 1:2){                           #1 迭代修改数量
  for(j in 1:26)
  prevswsc<-rbind(prevswsc,prevsws[[i]][[j]])
}
# for(j in 1:6){                           #1 迭代修改数量
#   prevswsc<-rbind(prevswsc,prevsws[[19]][[j]])
# }
prevswsc<-prevswsc[-c(1:10000),]
gc()

prevswsc<-rbind(prevswsc, cbind(c(520001:521807), prevsr_la[["mean"]], prevsr_la[["sig2"]]))  #1 迭代修改数量
prevswsc[,2]<-round(prevswsc[,2],digits = 5); prevswsc[,3]<-round(prevswsc[,3],digits = 5)
gc()

write.table(prevswsc, "mprevsws4.csv", sep = ",", row.names = F)   #1 迭代修改

rm(prevswsc)
rm(prevsws); rm(prevsr_la)
# 
# # ! change dataframe name at function file first #
# cl<-makeCluster(detectCores(),outfile="hprevs.txt")
# clusterExport(cl, list("btovs1ws","prekm"))
# clusterEvalQ(cl,{library(MuFiCokriging)})
# 
# system.time(
#   hprevsws<-parLapply(cl, c(1:52), hprevs)       #1 迭代修改数量
# )
# 
# stopCluster(cl)
# 
# hprevswsc<-hprevsws[[1]]
# for(i in 2:length(hprevsws)){
#   hprevswsc<-rbind(hprevswsc,hprevsws[[i]])
# }
# gc()
# hprevsr_la<-predict(prekm, newdata = btovs1ws[520001:521807, c(15,14,10,12,13,8,11)], type = "SK")     #1 迭代修改数量
# gc()
# hprevswsc<-rbind(hprevswsc, cbind(c(520001:521807), hprevsr_la[["mean"]], hprevsr_la[["sd"]]))
# gc()
# hprevswsc[,2]<-round(hprevswsc[,2],digits = 5); hprevswsc[,3]<-round(hprevswsc[,3],digits = 5)
# gc()
# 
# write.table(hprevswsc, "hprevsws4.csv", sep = ",", row.names = F)      #1 迭代修改
# 
# rm(hprevswsc); rm(hprevsws); rm(hprevsr_la)
# 
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
# 
# #* Selecting in virtual space *#
# # Iter0仅对ECs值（0/25/50℃）应用UCB和EGO选
# mprevsws<-read.csv("mprevsws0.csv")
# mprevsws[,"mpvsucb1"]<-mprevsws$V2+0.1*sqrt(mprevsws$V3)  #计算很快
# ze<-(mprevsws$V2-max(dirfs[,13]))/mprevsws$V3
# mprevsws[,"mpvsego"]<-mprevsws$V3*(dnorm(ze)+ze*pnorm(ze))
# mpvsucbind1<-order(mprevsws$mpvsucb1, decreasing = T)
# mpvsegoind<-order(mprevsws$mpvsego, decreasing = T)
# mprevsws[mpvsucbind1[1:20],]
# mprevsws[mpvsegoind[1:20],]
# #不加参数的EGO比不加参数的UCB更偏探索
# rm(ze)
# gc()
# mpvsucbo<-cbind(btovs1[mpvsucbind1[1:20],], mprevsws[mpvsucbind1[1:20],2:3])
# mpvsegoo<-cbind(btovs1[mpvsegoind[1:20],], mprevsws[mpvsegoind[1:20],2:3])
# rm(mprevsws)
# gc()
#
# hprevsws<-read.csv("hprevsws0.csv")
# gc()
# hprevsws[,"hpvsucb1"]<-hprevsws$V2+0.1*hprevsws$V3
# ze<-(hprevsws$V2-max(dirfs[,13]))/hprevsws$V3
# hprevsws[,"hpvsego"]<-hprevsws$V3*(dnorm(ze)+ze*pnorm(ze))
# hpvsucbind1<-order(hprevsws$hpvsucb1, decreasing = T)
# hpvsegoind<-order(hprevsws$hpvsego, decreasing = T)
# rm(ze)
# gc()
# hpvsucbo<-cbind(btovs1[hpvsucbind1[1:20],], hprevsws[hpvsucbind1[1:20],-1])
# hpvsegoo<-cbind(btovs1[hpvsegoind[1:20],], hprevsws[hpvsegoind[1:20],-1])
# rm(hprevsws)
# gc()
#
# sheetsl<-list("mvsucb"=mpvsucbo, "mvsego"=mpvsegoo, "hvsucb"=hpvsucbo,
#               "hvsego"=hpvsegoo)
# library(openxlsx)       #for write .xlsx
# write.xlsx(sheetsl, "ECE VSs iter0.xlsx")
#
# rm(btovs1)
# gc()
# rm(mpvsucbind1)
# rm(mpvsegoind)
# rm(hpvsucbind1)
# rm(hpvsegoind)
# gc()
#
# save.image("~/ECEdemo/ECE 6.0 AL.RData")
# 
#自Iter1开始对-70℃ECs和温域选
mprevsws<-read.csv("mprevsws4.csv")[,-1]             #1 迭代修改
hprevsws<-read.csv("hprevsws4.csv")[,-1]             #1 迭代修改
# 
# # 温域计算示意图
mprevsm1<-mprevsws[1012,]
for(i in 1:40){
  mprevsm1<-rbind(mprevsm1,mprevsws[12727*i+1012,])
}
mprevsm1<-cbind(V1=c(133,138,143,148,153,158,163,168,173,178,183,188,193,198,
                        203,208,213,218,223,228,233,238,243,248,253,258,263,268,
                        273,278,283,288,293,298,303,308,313,318,323,328,333), mprevsm1)
mprevsm1$V3<-sqrt(mprevsm1$V3); mprevsm1<-as.data.frame(mprevsm1)
# mprep<-ggplot(data = mprevsm1,aes(x=V1,y=V2),shape="0")+
#   geom_point(size=3)+
#   labs(x="T(K)",y="ECs(1e-6K▪m/V)")+
#   #xlim(0,1)+ylim(-15,20)+
#   theme_bw(base_size = 27)+
#   theme(panel.grid.major = element_blank(),
#         panel.grid.minor = element_blank(),
#         axis.text = element_text(face = "bold", color = "black", size = 23, family = "serif"),
#         axis.title = element_text(face = "bold", family = "serif"),
#         axis.ticks.length = unit(-0.25, "cm"),
#         legend.title = element_blank(),
#         legend.text = element_text(face="bold",family="serif",size=20),
#         legend.position = c(0.82,0.89),legend.background = element_blank(),
#         plot.margin = unit(c(0, 0.1, 0, 0), "cm"))
# mprep+geom_line(data=mprevsm1, aes(x=V1,y=V2),size=2, color="purple")+
#   geom_ribbon(mapping=aes(ymin = V2-0.05*V3, ymax = V2+0.05*V3),data=mprevsm1,alpha=0.2,fill="purple")+
#   geom_hline(yintercept = max(mprevsm1$V2)*0.8, size=1.2, color="grey")
# 
# ! change number at function file first #
#cluster initialization
cores<-detectCores()
cl<-makeCluster(cores,outfile="mmoprevs.txt")
clusterExport(cl, list("mprevsws"))

system.time(
  mmoprer<-parLapply(cl, c(1:12727), mmoprevs)      #1 迭代修改数量
)

stopCluster(cl)
save.image("~/ECEdemo/ECE 6.0 AL.RData")

# ! change number at function file first #
#cluster initialization
cores<-detectCores()
cl<-makeCluster(cores,outfile="hmoprevs.txt")
clusterExport(cl, list("hprevsws"))

system.time(
  hmoprer<-parLapply(cl, c(1:12727), hmoprevs)      #1 迭代修改数量
)

stopCluster(cl)
save.image("~/ECEdemo/ECE 6.0 AL.RData")

mmopreall<-as.data.frame(t(mmoprer[[1]][1:4]))
for(i in 2:length(mmoprer)){
  mmopreall<-rbind(mmopreall,t(mmoprer[[i]][1:4]))
}
mmopreall[,"mpvsucb1"]<-mmopreall$V1+0.1*mmopreall$V2
ze<-(mmopreall$V1-max(mmopreall$V1))/mmopreall$V2
mmopreall[,"mpvsego1"]<-mmopreall$V2*(dnorm(ze)+ze*pnorm(ze))
mmopreall[,"mpvsucb2"]<-mmopreall$V3+0.1*mmopreall$V4
ze<-(mmopreall$V3-max(mmopreall$V3))/mmopreall$V4
mmopreall[,"mpvsego2"]<-mmopreall$V4*(dnorm(ze)+ze*pnorm(ze))
#加权和
mmopreall$mpvsucbs<-mmopreall$mpvsucb1*(mean(mmopreall$mpvsucb2)/mean(mmopreall$mpvsucb1))+mmopreall$mpvsucb2
mmopreall$mpvsegos<-mmopreall$mpvsego1*(mean(mmopreall$mpvsego2,na.rm = T)/mean(mmopreall$mpvsego1))+mmopreall$mpvsego2
mpvsucbsind<-order(mmopreall$mpvsucbs, decreasing = T)
mpvsegosind<-order(mmopreall$mpvsegos, decreasing = T)
rm(ze)
gc()
mpvsucbs<-cbind(btovs1wsm[mpvsucbsind[1:20],], mmopreall[mpvsucbsind[1:20],])
mpvsegos<-cbind(btovs1wsm[mpvsegosind[1:20],], mmopreall[mpvsegosind[1:20],])
gc()

hmopreall<-as.data.frame(t(hmoprer[[1]][1:4]))
for(i in 2:length(hmoprer)){
  hmopreall<-rbind(hmopreall,t(hmoprer[[i]][1:4]))
}
hmopreall[,"hpvsucb1"]<-hmopreall$V1+0.1*hmopreall$V2
ze<-(hmopreall$V1-max(hmopreall$V1))/hmopreall$V2
hmopreall[,"hpvsego1"]<-hmopreall$V2*(dnorm(ze)+ze*pnorm(ze))
hmopreall[,"hpvsucb2"]<-hmopreall$V3+0.1*hmopreall$V4
ze<-(hmopreall$V3-max(hmopreall$V3))/hmopreall$V4
hmopreall[,"hpvsego2"]<-hmopreall$V4*(dnorm(ze)+ze*pnorm(ze))
#加权和
hmopreall$hpvsucbs<-hmopreall$hpvsucb1*(mean(hmopreall$hpvsucb2)/mean(hmopreall$hpvsucb1))+hmopreall$hpvsucb2
hmopreall$hpvsegos<-hmopreall$hpvsego1*(mean(hmopreall$hpvsego2,na.rm = T)/mean(hmopreall$hpvsego1))+hmopreall$hpvsego2
hpvsucbsind<-order(hmopreall$hpvsucbs, decreasing = T)
hpvsegosind<-order(hmopreall$hpvsegos, decreasing = T)
rm(ze)
gc()
hpvsucbs<-cbind(btovs1wsm[hpvsucbsind[1:20],], hmopreall[hpvsucbsind[1:20],])
hpvsegos<-cbind(btovs1wsm[hpvsegosind[1:20],], hmopreall[hpvsegosind[1:20],])
gc()

save.image("~/ECEdemo/ECE 6.0 AL.RData")

sheetsl<-list("mvsucb"=mpvsucbs, "mvsego"=mpvsegos, "hvsucb"=hpvsucbs,
              "hvsego"=hpvsegos)
library(openxlsx)       #for write .xlsx
write.xlsx(sheetsl, "ECE VSs iter4.xlsx")          #1 迭代修改
# 
