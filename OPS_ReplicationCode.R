library(caret)     # createDataPartition(), multiClassSummary()
library(foreign)   # read.arff()
library(stargazer) # stargazer()
library(tidyverse)
library(data.table)

setwd("H:/jxh/")
source("./R Document/OPS_function.R")

###############################################################
##  Code for Table 1 in Section 5.1 (Experiment 1 - Case A)  ##
###############################################################

print("---Table 1---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 1000
n = 3000

## Model setup
pp1 = c(0.25, 0.25, 0.25, 0.25)
pp2 = c(0.10, 0.10, 0.10, 0.70)
Rnum = length(pp1)
intercept = 2.4
BB = c(5, 10)
SK = 50

## Begin repetitions
RES = list()
for (iter in 1:Num_iter){
  
  print(iter)  
  R = c()
  
  ## Balanced classes ##
  
  ## Feature screening for 0 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Main", B = BB[1], NoD = 0)
  Y = res$Y; X = res$X; S = res$S
  Res = Str_Main_CDD(X, Y, S, SK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Feature screening for 1 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Main", B = BB[1], NoD = 1)
  Y = res$Y; X = res$X; S = res$S
  Res = Str_Main_CDD(X, Y, S, SK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Feature screening for 2 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Main", B = BB[1], NoD = 2)
  Y = res$Y; X = res$X; S = res$S
  Res = Str_Main_CDD(X, Y, S, SK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr1 = RES
num_iter = length(rr1)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 5)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr1[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 5)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES1 = Summ[wz, ]

## Output Table 1 in subfolder "tables"
RES1[, 1:5] = round(RES1[, 1:5], 2)
colnames(RES1) = c("SSR", "PSR", "FDR", "wRank", "NDD")
NoD = c(0, rep(" ", 2), 1, rep(" ", 2), 2, rep(" ", 2))
Method = rep(c("PC", "IG", "GI"), 3)
Table1 = cbind(NoD, Method, RES1)
Table1 = as.data.frame(Table1)
stargazer(as.matrix(Table1))
#write_xlsx(Table1, here("Tables", "Table1.xlsx"))


###############################################################
##  Code for Table 2 in Section 5.1 (Experiment 1 - Case B)  ##
###############################################################

print("---Table 2---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 50
n = 3000

## Model setup
pp1 = c(1/3, 1/3, 1/3)
pp2 = c(0.1, 0.1, 0.8)
Rnum = length(pp1)
intercept = 2.4
BB = c(5, 10)
IK = 50

## Begin repetitions
RES = list()
for (iter in 1:Num_iter) {
  
  print(iter)  
  R = c()
  
  ## Balanced classes ##
  
  ## Interaction screening for 0 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Inter", B = BB[1], NoD = 0)
  Y = res$Y; X = res$X; I = res$I
  Res = Str_Inter_CDD(X, Y, I, IK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  ## Interaction screening for 1 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Inter", B = BB[1], NoD = 1)
  Y = res$Y; X = res$X; I = res$I
  Res = Str_Inter_CDD(X, Y, I, IK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  ## Interaction screening for 2 concept drift streaming data
  res = gen_streams_mf(n ,p, pp1, intercept, effect = "Inter", B = BB[1], NoD = 2)
  Y = res$Y; X = res$X; I = res$I
  Res = Str_Inter_CDD(X, Y, I, IK, B = BB[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr2 = RES
num_iter = length(rr2)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 5)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr2[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 5)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES2 = Summ[wz, ]

## Output Table 2 in subfolder "tables"
RES2[, 1:4] = round(RES2[, 1:4], 2)
colnames(RES2) = c("SSR", "PSR", "FDR", "wRank", "NDD")
NoD = c(0, rep(" ", 2), 1, rep(" ", 2), 2, rep(" ", 2))
Method = rep(c("PC", "CV", "GS"), 3)
Table2 = cbind(NoD, Method, RES2)
Table2 = as.data.frame(Table2)
stargazer(as.matrix(Table2))
# write_xlsx(Table2, here("Tables", "Table2.xlsx"))


###############################################################
##  Code for Table 3 in Section 5.1 (Experiment 2 - Case C)  ##
###############################################################

print("---Table 3---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 1000
n = 3000

## Model setup
SK = 50
MM = c(10, 30)
hash_family <<- generate_hash_family(k = 2^9, P = 10007)
epsilons = ( 2*log(1/seq(0.05, 0.25, 0.10)-1) ) %>% round(2)

## Begin repetitions
RES = list()
for (iter in 1:Num_iter){
  
  print(iter)  
  R = c()
  
  ## Generate response and feature matrix
  res = gen_dis_sf(n ,p, effect = "Main")
  Y = res$Y; X = res$X; S = unlist(res$S)
  
  ## Privacy mechanism = "OUE" with epsilon = 5.89
  Res = Dis_Main_LDP(X, Y, S, SK, m = MM[1], mechanism = "OUE", epsilon = epsilons[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Privacy mechanism = "OUE" with epsilon = 3.47
  Res = Dis_Main_LDP(X, Y, S, SK, m = MM[1], mechanism = "OUE", epsilon = epsilons[2])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Privacy mechanism = "OUE" with epsilon = 2.20
  Res = Dis_Main_LDP(X, Y, S, SK, m = MM[1], mechanism = "OUE", epsilon = epsilons[3])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr3 = RES
num_iter = length(rr3)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 4)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr3[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 4)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES3 = Summ[wz, ]

## Output Table 3 in subfolder "tables"
RES3[, 1:4] = round(RES3[, 1:4], 2)
colnames(RES3) = c("SSR", "PSR", "FDR", "wRank")
epsilon = c(epsilons[1], rep(" ", 2), epsilons[2], 
            rep(" ", 2), epsilons[3], rep(" ", 2))
Method = rep(c("PC", "IG", "GI"), 3)
Table3 = cbind(epsilon, Method, RES3)
Table3 = as.data.frame(Table3)
stargazer(as.matrix(Table3))
#write_xlsx(Table3, here("Tables", "Table3.xlsx"))


###############################################################
##  Code for Table 4 in Section 5.1 (Experiment 2 - Case D)  ##
###############################################################

print("---Table 4---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 50
n = 3000

## Model setup
IK = 50
MM = c(10, 30)
hash_family <<- generate_hash_family(k = 2^9, P = 10007)
epsilons = ( 2*log(1/seq(0.05, 0.25, 0.10)-1) ) %>% round(2)

## Begin repetitions
RES = list()
for (iter in 1:Num_iter) {
  
  print(iter)  
  R = c()
  
  ## Generate response and feature matrix
  res = gen_dis_sf(n ,p, effect = "Inter")
  Y = res$Y; X = res$X; I = do.call(cbind, res$I)
  
  ## Privacy mechanism = "OUE" with epsilon = 5.89
  Res = Dis_Inter_LDP(X, Y, I, IK, m = MM[1], mechanism = "OUE", epsilon = epsilons[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  ## Privacy mechanism = "OUE" with epsilon = 3.47
  Res = Dis_Inter_LDP(X, Y, I, IK, m = MM[1], mechanism = "OUE", epsilon = epsilons[2])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  ## Privacy mechanism = "OUE" with epsilon = 2.20
  Res = Dis_Inter_LDP(X, Y, I, IK, m = MM[1], mechanism = "OUE", epsilon = epsilons[3])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr4 = RES
num_iter = length(rr4)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 4)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr4[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 4)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES4 = Summ[wz, ]

## Output Table 4 in subfolder "tables"
RES4[, 1:4] = round(RES4[, 1:4], 2)
colnames(RES4) = c("SSR", "PSR", "FDR", "wRank")
epsilon = c(epsilons[1], rep(" ", 2), epsilons[2], 
            rep(" ", 2), epsilons[3], rep(" ", 2))
Method = rep(c("PC", "CV", "GS"), 3)
Table4 = cbind(epsilon, Method, RES4)
Table4 = as.data.frame(Table4)
stargazer(as.matrix(Table4))
# write_xlsx(Table4, here("Tables", "Table4.xlsx"))


###############################################################
##  Code for Table 5 in Section 5.1 (Experiment 3 - Case E)  ##
###############################################################

print("---Table 5---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 1000
n = 3000

## Model setup
SK = 50
BB = c(5)
MM = c(3)
hash_family <<- generate_hash_family(k = 2^9, P = 10007)
epsilons = ( 2*log(1/seq(0.05, 0.25, 0.10)-1) ) %>% round(2)

## Begin repetitions
RES = list()
for (ii in 1:Num_iter){
  
  print(ii)  
  R = c()
  
  ## Privacy mechanism = "OUE"
  res = gen_streams_lg(n, p, effect = "Main", B = BB, NoD = 0)
  Y = res$Y; X = res$X; S = res$S
  
  Res = Dis_Str_Main(X, Y, S, SK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  Res = Dis_Str_Main(X, Y, S, SK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[2])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  Res = Dis_Str_Main(X, Y, S, SK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[3])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr5 = RES
num_iter = length(rr5)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 5)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr5[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 5)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES5 = Summ[wz, ]

## Output Table 5 in subfolder "tables"
RES5[, 1:4] = round(RES5[, 1:4], 2)
colnames(RES5) = c("SSR", "PSR", "FDR", "wRank", "NDD")
epsilon = c(epsilons[1], rep(" ", 2), epsilons[2], 
            rep(" ", 2), epsilons[3], rep(" ", 2))
Method = rep(c("PC", "IG", "GI"), 3)
Table5 = cbind(epsilon, Method, RES5)
Table5 = as.data.frame(Table5)
stargazer(as.matrix(Table5))
# write_xlsx(Table5, here("Tables", "Table5.xlsx"))


###############################################################
##  Code for Table 6 in Section 5.1 (Experiment 3 - Case F)  ##
###############################################################

print("---Table 6---")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Set number of features and observations
p = 50
n = 3000

## Model setup
IK = 50
BB = c(5)
MM = c(3)
hash_family <<- generate_hash_family(k = 2^9, P = 10007)
epsilons = ( 2*log(1/seq(0.05, 0.25, 0.10)-1) ) %>% round(2)

## Begin repetitions
RES = list()
for (ii in 1:Num_iter){
  
  print(ii)  
  R = c()
  
  ## Privacy mechanism = "OUE"
  res = gen_streams_lg(n, p, effect = "Inter", B = BB, NoD = 0)
  Y = res$Y; X = res$X; I = res$I
  
  Res = Dis_Str_Inter(X, Y, I, IK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[1])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  Res = Dis_Str_Inter(X, Y, I, IK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[2])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  Res = Dis_Str_Inter(X, Y, I, IK, B = BB, m = MM, mechanism = "OUE", epsilon = epsilons[3])
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_CV)
  R = rbind(R, Res$RR_GS)
  
  RES = c(RES, list(R))
  
}

## Summarize the results 
rr6 = RES
num_iter = length(rr6)
RESf = lapply(1:9, function(h) return(matrix(0, num_iter, 5)))

for (ii in 1:num_iter){
  for (jj in 1:9){
    RESf[[jj]][ii, ] = rr6[[ii]][jj, ]
  } 
}

Summ = matrix(0, 9, 5)
for (ii in 1:9){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9)
RES6 = Summ[wz, ]

## Output Table 6 in subfolder "tables"
RES6[, 1:4] = round(RES6[, 1:4], 2)
colnames(RES6) = c("SSR", "PSR", "FDR", "wRank", "NDD")
epsilon = c(epsilons[1], rep(" ", 2), epsilons[2], 
            rep(" ", 2), epsilons[3], rep(" ", 2))
Method = rep(c("PC", "CV", "GS"), 3)
Table6 = cbind(epsilon, Method, RES6)
Table6 = as.data.frame(Table6)
stargazer(as.matrix(Table6))
# write_xlsx(Table6, here("Tables", "Table6.xlsx"))


#####################################################
##  Real Data Analysis: spam email classification  ##
#####################################################

## Load spam_data dataset (n = 9324)
spam_data = read.arff("./data/spam_corpus.arff")  # spam_data
colnames(spam_data) = make.names(colnames(spam_data))
n = nrow(spam_data)
p = ncol(spam_data)

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Initialization
BB = c(9)  # 4, 7, 9
SK = c(10)

## Begin repetitions
RES = list()
for (rep in 1:Num_iter) {
  
  print(rep)
  R = c()
  
  ## Training and test set partition
  trainIndex = 1:(n/BB*(BB-1))
  train = spam_data[trainIndex, ] 
  test = spam_data[-trainIndex, ] 
  
  X_train = train[,-p] #%>% mutate(across(everything(), ~ as.numeric(as.character(.))))
  Y_train = train[, p]
  X_test = test[,-p] #%>% mutate(across(everything(), ~ as.numeric(as.character(.))))
  Y_test = test[, p]
  
  ## Feature screening for gradual concept drift streaming data
  Res = Str_Email_RDA(X_train, Y_train, X_test, Y_test, SK, BB-1)  
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  RES = c(RES, list(R))
  
}

## Summarize the results of real data analysis
rr7 = RES
num_iter = length(rr7)
RESf = lapply(1:3, function(h) return(matrix(0, num_iter, 4)))

for (ii in 1:num_iter){
  for (jj in 1:3){
    RESf[[jj]][ii, ] = rr7[[ii]][jj, ]
  } 
}

Summ = matrix(0, 3, 4)
for (ii in 1:3){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3)
RES7 = Summ[wz, ]

## Output Table 7 in subfolder "tables"
RES7[, 1:4] = round(RES7[, 1:4], 4)
colnames(RES7) = c("Accuracy", "F1-score", "Precision", "Recall")
Method = rep(c("PC", "IG", "GI"), 1)
Table7 = cbind(Method, RES7)
Table7 = as.data.frame(Table7)
stargazer(as.matrix(Table7))
#write_xlsx(Table7, here("Tables", "Table7.xlsx"))


#####################################################
##  Real Data Analysis: cancer tumors detection    ##
#####################################################

## Load gene expression dataset
# gastric cancer
gene_data = fread("./data/gastric_cancer.csv", header = TRUE) %>% 
  # filter(condition %in% c("01", "GTEX")) %>% 
  mutate(condition = ifelse(condition == "01", "Cancer", "Healthy"))
colnames(gene_data) = make.names(colnames(gene_data))

# TCGA-PANCAN
data = fread("./data/TCGA-PANCAN-HiSeq-801x20531/data.csv")
labels = fread("./data/TCGA-PANCAN-HiSeq-801x20531/labels.csv", header = T)
gene_data = inner_join(labels, data, by = "V1") %>% select(-V1)

## breast cancer
gene_data = fread("./data/Breast_GSE22820.csv") %>% .[,-1]
colnames(gene_data)[-1] = paste0("V", 1:(ncol(gene_data)-1))

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Initialization
MM = c(3)
SK = c(50)
hash_family <<- generate_hash_family(k = 2^9, P = 10007)
epsilons = ( 2*log(1/seq(0.05, 0.25, 0.10)-1) ) %>% round(2)

## Begin repetitions
RES = list()
for (rep in 1:Num_iter) {
  
  print(rep)
  R = c()
  
  ## Training and test set partition
  trainIndex = createDataPartition(gene_data$condition, p = 0.8, list = FALSE, times = 1)
  X_train = gene_data[trainIndex,-1] %>% as.data.frame()
  Y_train = gene_data[trainIndex, 1][[1]] %>% as.factor()
  X_test = gene_data[-trainIndex,-1] %>% as.data.frame()
  Y_test = gene_data[-trainIndex, 1][[1]] %>% as.factor()
  
  ## Feature screening without privacy-preservation
  Res = Dis_Gene_RDA(X_train, Y_train, X_test, Y_test, SK, MM, mechanism = "OLH", epsilon = "non-private")  
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Privacy-preserving feature screening with epsilon = 5.89
  Res = Dis_Gene_RDA(X_train, Y_train, X_test, Y_test, SK, MM, mechanism = "OLH", epsilon = epsilons[1])  
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Privacy-preserving feature screening with epsilon = 3.47
  Res = Dis_Gene_RDA(X_train, Y_train, X_test, Y_test, SK, MM, mechanism = "OLH", epsilon = epsilons[2])  
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  ## Privacy-preserving feature screening with epsilon = 2.20
  Res = Dis_Gene_RDA(X_train, Y_train, X_test, Y_test, SK, MM, mechanism = "OLH", epsilon = epsilons[3])  
  R = rbind(R, Res$RR_PC)
  R = rbind(R, Res$RR_IG)
  R = rbind(R, Res$RR_GI)
  
  RES = c(RES, list(R))
  
}

## Summarize the results of real data analysis
rr8 = RES
num_iter = length(rr8)
RESf = lapply(1:12, function(h) return(matrix(0, num_iter, 4)))

for (ii in 1:num_iter){
  for (jj in 1:12){
    RESf[[jj]][ii, ] = rr8[[ii]][jj, ]
  } 
}

Summ = matrix(0, 12, 4)
for (ii in 1:12){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3, 4:6, 7:9, 10:12)
RES8 = Summ[wz, ]

## Output Table 8 in subfolder "tables"
RES8[, 1:4] = round(RES8[, 1:4], 4)
colnames(RES8) = c("Accuracy", "F1-score", "Precision", "Recall")
epsilon = c("non-private", rep(" ", 2), epsilons[1], rep(" ", 2), 
            epsilons[2], rep(" ", 2), epsilons[3], rep(" ", 2))
Method = rep(c("PC", "IG", "GI"), 4)
Table8 = cbind(epsilon, Method, RES8)
Table8 = as.data.frame(Table8)
stargazer(as.matrix(Table8))
#write_xlsx(Table8, here("Tables", "Table8.xlsx"))


#####################################################
##  Real Data Analysis: change point detection     ##
#####################################################

## Load Fashion-MNIST dataset
mnist_data = fread("./data/fashion-mnist_train.csv")

## Set seed and number of repetitions
set.seed(1)
Num_iter = 100

## Initialization
BB = c(10)

## Begin repetitions
RES = list()
for (rep in 1:Num_iter) {
  
  print(rep)
  R = c()
  
  ## Change point detection for scenario (i)
  Res = Str_Image_RDA(mnist_data, BB, Scenario = "i")
  R = rbind(R, Res$RR_CDD)
  
  ## Change point detection for scenario (ii)
  Res = Str_Image_RDA(mnist_data, BB, Scenario = "ii")
  R = rbind(R, Res$RR_CDD)
  
  ## Change point detection for scenario (iii)
  Res = Str_Image_RDA(mnist_data, BB, Scenario = "iii")
  R = rbind(R, Res$RR_CDD)
  
  RES = c(RES, list(R))
  
}

## Summarize the results of real data analysis
rr9 = RES
num_iter = length(rr9)
RESf = lapply(1:3, function(h) return(matrix(0, num_iter, 4)))

for (ii in 1:num_iter){
  for (jj in 1:3){
    RESf[[jj]][ii, ] = rr9[[ii]][jj, ]
  } 
}

Summ = matrix(0, 3, 4)
for (ii in 1:3){
  Summ[ii, ] = colMeans(RESf[[ii]])
}

wz = c(1:3)
RES9 = Summ[wz, ]

## Output Table 9 in subfolder "tables"
RES9[, 1:4] = round(RES9[, 1:4], 4)
colnames(RES9) = c("NoD", "P", "TP", "TPP")
Scenario = c("i", "ii", "iii")
Table9 = cbind(Scenario, RES9)
Table9 = as.data.frame(Table9)
stargazer(as.matrix(Table9))
#write_xlsx(Table9, here("Tables", "Table9.xlsx"))