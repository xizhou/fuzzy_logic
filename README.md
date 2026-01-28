Bi-term Association Based on Fuzzy Logic  
==========
This project is based on the paper titled "Bi-term Association Based on Fuzzy Logic". Bi-term associations are defined as contextually grounded relationships that extend co-occurrence analysis while avoiding the data annotation requirements of traditional RE. Key contributions include:  a fuzzy logic framework for graded membership assignment to capture uncertainty and relationship strength,  design of complex fuzzy rules within a lightweight zero-shot LLM, and detailed demonstration of four conceptual case studies in diverse fields, ranging from simple to complex rule design.
## Authors

[刘文粟] (Liu Wensu)

[万景] (Wan Jing)

[吕娜] (Lv Na)

[周晓北] (Zhou Xiaobei)

## LLM setup  
   
The proposed fuzzy method uses the Qwen3:30b-a3b (~18 GB) via Q4KM quantization hosted on Ollama. The model was deployed in a zero-shot configuration, requiring no fine-tuning for the target tasks. It is configured with the following parameters:

seed: 123 (ensures reproducibility of random processes)
top_p: 0.95 (nucleus sampling for diverse yet coherent outputs)  
repeat_penalty: 1.1 (discourages repetitive token generation)
temperature: 0.6 (controls output randomness, favoring consistency over exploration)  
top_k: 20 (limits token selection to top 20 most probable candidates)
num_ctx: 32768 (context window size for input text processing)
min_p: 0 (minimum probability threshold for token sampling) 
num_predict: -1 (generates output until the context limit or stopping criteria are reached).  


## Usage

The orignal datasets came from: https://github.com/GaoxiangLuo/LLM-BioMed-NER-RE/tree/main/data.

Do the relation extraction (RE) tasks for n2c2 dataset, please go to the folder data/n2c2, then run:

```r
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

```



Do the relation extraction (RE) tasks for for GAD dataset,  please go to the folder data/GAD, the run:

```r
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

```

For more examples (example1/2 and knock), pleasse see the scripts in the src folder. 
