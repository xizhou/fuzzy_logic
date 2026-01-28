dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data//GAD"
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
    x <- paste0("**INPUT**:",x)
    id <- f[i,id_in_original_dataset]
    promp <- read_file('prompt_fuzzy_GAD.txt')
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
y[,pred:=as.numeric(relations)]
y[,relations:=NULL]
y[,labels:=f[,labels]]



fwrite(y,file="result_fuzzy_GAD.csv")

p <- y[,labels]
test_y <- y[,pred]

library(caret)
con <- confusionMatrix(as.factor(p),as.factor(test_y),
   mode="everything")
con

acc <- as.numeric(con$overall["Accuracy"])
sens <- mean(con$byClass["Sensitivity"])
spec <- mean(con$byClass["Specificity"])
prec <- mean(con$byClass["Precision"])
reca <- mean(con$byClass["Recall"])
f1 <- mean(con$byClass["F1"])




res <- list(acc=acc,sens=sens,spec=spec,prec=prec,reca=reca,f1=f1,ave_time=tt[[3]]/nr)


sink("benchmark_fuzzy_GAD.txt")
   print(res)
sink()



   (11),"The hybridization @GENE$ genotype at the site of 2257 in EXON2 of insulin-receptor gene might have a candidate gene to serve as a protective factor for @DISEASE$.",A(x)=0
   (12),"The strong association of specific haplotypes with some predominant @GENE$ mutations underlying PCG and the observed geographical clustering, probably due to @DISEASE$ effects, may be useful for predictive testing.",A(x)=0
   (13),"These findings provide strong evidence of which IFN-gamma CA repeat and @GENE$ GT repeat polymorphisms influence the risk of @DISEASE$ for children in Taiwan.",A(x)=1
   (14),"The results reported in this study suggest that @GENE$ polymorphism is a genetic susceptibility factor involved in the carcinogenesis of cervical cancer, and also that the analysis of the allelic profile of populations in different geographic locations may help to understand the incidence of @DISEASE$ worldwide.",A(x)=1
   (15),"Polymorphisms of the tPA or @GENE$ genes probably do not significantly influence the risk of anerial @DISEASE$ thrombosis, or pregnancy morbidity in patients with aPL.",A(x)=0
   (16),"The data indicate that genetic variants within @GENE$ contribute significantly to IgE regulation and manifestation of @DISEASE$ diseases.",A(x)=0
   (17),"Our data suggest that the @GENE$ 5 non-coding region polymorphism modulates NER capacity and is associated with decreased @DISEASE$ risk, especially in the presence of exposure to tobacco carcinogens.",A(x)=1
   (18),"we report significant association of variants of @GENE$ with @DISEASE$ and ischemic stroke subtypes among whites.",A(x)=1
   (19),"It is not likely that @GENE$ mutations are responsible for as much as 25% of @DISEASE$.",A(x)=0
   (20),"the mutations within the @GENE$ domain of EGFR were found to specifically occur in @DISEASE$ patients with a low exposure of tobacco smoking.",A(x)=0