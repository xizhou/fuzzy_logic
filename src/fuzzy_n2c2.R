dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/2018_n2c2"
setwd(dir)
library(readr)
library(ollamar)
library(RJSONIO)
library(data.table)
f <- fread("test_200.csv",header=T)
nr <- nrow(f)
y <- list()
options(width=240)

tt <- system.time(
for(i in seq(nr))
{
 
    x <- f[i,text]
    x <- gsub("\\'","",x)
    x <- paste0("**text**:",x)
    id <- f[i,id_in_original_dataset]
    promp <- read_file('prompt_fuzzy_n2c2.txt')
    cmd <- paste(x,promp,sep="\n")
    cmd <- paste0("ollama run qwen3:30b-a3b-m   --keepalive 0 ","'",cmd,"'"," > out.txt")
    system(cmd)
    #Sys.sleep(1)
    d <- read_file('out.txt')
    d <- gsub(".*done thinking","",d)
    #d <- gsub(".*think","",d)
    d <- gsub(".*```json(.*?)```.*","\\1",d)
    #d <- gsub(".*```(.*?)```.*","\\1",d)
    d <- fromJSON(d)
    d <- do.call("rbind",d)
    d <- data.table(id=id,d)
    print(d)
    y[[i]] <- d
    cat("iteration_i = ",i,"\n")
})
 
y <- rbindlist(y)
y[,pred:=relations]
y[,relations:=NULL]
y[,labels:=f[,labels]]



fwrite(y,file="result_fuzzy_n2c2.csv")

p <- y[,labels]
test_y <- y[,pred]

library(caret)
con <- confusionMatrix(as.factor(p),as.factor(test_y),
   mode="everything")
con

acc <- as.numeric(con$overall["Accuracy"])
sens <- mean(con$byClass[,"Sensitivity"])
spec <- mean(con$byClass[,"Specificity"])
prec <- mean(con$byClass[,"Precision"])
reca <- mean(con$byClass[,"Recall"])
f1 <- mean(con$byClass[,"F1"],na.rm=T)




res <- list(acc=acc,sens=sens,spec=spec,prec=prec,reca=reca,f1=f1,ave_time=tt[[3]]/nr)


sink("benchmark_fuzzy_n2c2.txt")
   print(res)
sink()


#A(x) = in x both XXX and YYY occur, relations ('STRENGTH-DRUG', 'ROUTE-DRUG', 'FREQUENCY-DRUG', 'FORM-DRUG', 'DOSAGE-DRUG', 'REASON-DRUG', 'DURATION-DRUG', or 'ADE-DRUG') between XXX and YYY exists  = 1. 