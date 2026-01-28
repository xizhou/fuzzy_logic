cd /Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/knock 

esearch -db gds -query 'overexpression[All Fields] OR knockdown[All Fields] OR knockout[All Fields] OR knock[All Fields] OR crisper[All Fields] OR cas9[All Fields] AND "Homo sapiens"[porgn] AND "rnaseq counts"[Filter] AND ("2010/01/01"[PDAT] : "2025/06/01"[PDAT])'|efetch -format docsum >geo_tmp.txt
cat geo_tmp.txt|xtract -pattern DocumentSummary -element BioProject >bio_tmp.txt
cat bio_tmp.txt|epost -db bioproject|esummary|xtract -pattern DocumentSummary -element Project_Acc Project_Description > bioproject.txt
cat geo_tmp.txt| xtract -pattern DocumentSummary -tab "|" -sep "@" -def "NA" -element BioProject PubMedIds/int GSE GPL taxon Sample/Accession Sample/Title > geo.txt





dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/knock"
library(data.table)
library(dplyr)
setwd(dir)
f <- fread("geo.txt",sep="|",header=FALSE)
x <- f[,unique(V3)]



dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/odo/data/count"
setwd(dir)
yy <- 'wget --content-disposition "https://www.ncbi.nlm.nih.gov/geo/download/?type=rnaseq_counts&acc=GSExxxxx&format=file&file=GSExxxxx_raw_counts_GRCh38.p13_NCBI.tsv.gz"'
for(i in seq(x))
{
   xi <- x[i]
   yi <- gsub("xxxxx",xi,yy)
   system(yi)
   cat("i",i,"\n")
   Sys.sleep(1)
}

dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/odo/data/fpkm"
setwd(dir)
yy <- 'wget --content-disposition "https://www.ncbi.nlm.nih.gov/geo/download/?type=rnaseq_counts&acc=GSExxxxx&format=file&file=GSExxxxx_norm_counts_FPKM_GRCh38.p13_NCBI.tsv.gz"'
for(i in seq(x))
{
   xi <- x[i]
   yi <- gsub("xxxxx",xi,yy)
   system(yi)
   cat("i",i,"\n")
   Sys.sleep(1)
}

dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/odo/data/tpm"
setwd(dir)
yy <- 'wget --content-disposition "https://www.ncbi.nlm.nih.gov/geo/download/?type=rnaseq_counts&acc=GSExxxxx&format=file&file=GSExxxxx_norm_counts_TPM_GRCh38.p13_NCBI.tsv.gz"'
for(i in seq(x))
{
   xi <- x[i]
   yi <- gsub("xxxxx",xi,yy)
   system(yi)
   cat("i",i,"\n")
   Sys.sleep(1)
}



dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/knock"
library(data.table)
library(dplyr)
setwd(dir)
f <- fread("geo.txt",sep="|",header=FALSE)
f1 <- fread("bioproject.txt",header=FALSE)
x <- f1[,V2]
#x <- gsub(".*Overall design: ","",x)
f1[,V8:=x]
f1[,V2:=NULL]
f <- merge(f,f1,all.x=TRUE)
names(f) <- c("bioproject","pmid","gse","gpl","taxon","gsm","title","design")
fwrite(f,file="geo_all.txt",sep="|")








dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/knock"
setwd(dir)
library(readr)
library(ollamar)
library(RJSONIO)
library(data.table)
f <- fread("geo_all.txt",sep="|")
set.seed(100)
s <- sample(nrow(f),200)
f <- f[s,]
nr <- nrow(f)
y <- list()
options(width=240)
for(i in 1:nr)
{
   title <- f[i,title]
   title <- strsplit(title,"@")[[1]]
   gse <- paste0("gse",f[i,gse])
   gsm <- f[i,gsm]
   gsm <- strsplit(gsm,"@")[[1]]
   design <- f[i,design]
   design <- paste0("design:",design)  
   x <- data.table(gsm=gsm,title=title)
   x1 <- copy(x)
   if(nrow(x1>0))
   {
      x1 <- split(x1,ceiling(seq(nrow(x1))/1000))
      for(j in seq(x1))
      {
         y[[gse]][[j]] <- list(design=design,x=x1[[j]],gse=gse)
   
      } 
   }
}
y <- unlist(y,recursive=FALSE,use.names=FALSE)


y1 <- list()
#S <- c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,19,24,27,31,36,46,53,70,74,83,92)
#for(i in S)
# #for(i in rep(c(92),each=1))
for(i in seq(y))
{
    para <- c("**实验样本信息**")
    para <- paste(para,collapse="\n")
    x <- y[[i]]$x
    design <- y[[i]]$design
    gse <- y[[i]]$gse
    tmp <- data.table(gsm=x$gsm,condition=NA,target=NA,title=x$title,gse=gse) 
    s <- paste(c("gsm|title",apply(x,1,paste0,collapse = "|"),design),collapse = "\n")
    s <- gsub("\\'","",s)
    s <- gsub("design","**design**",s)
    s <- gsub("gsm\\|title","**gsm|title**:",s) 
    promp <- read_file('prompt_knock_sample.txt')
    cmd <- paste(para,s,promp,sep="\n")
    cmd <- paste0("ollama run qwen3:30b-a3b-m --keepalive 0 ","'",cmd,"'"," >out.txt")
    j <- 0
    id1 <- id2 <- TRUE
    while((id1|id2)&j<=3)
    {
       try(system(cmd),silent=TRUE)
       Sys.sleep(1)
       #n <- ntoken(tokens(s))
       d <- read_file('out.txt')
       d <- gsub(".*done thinking","",d)
       d <- gsub(".*```json(.*?)```.*","\\1",d)
       d <- try(fromJSON(d),silent=TRUE)
       d <- try(do.call("rbind",d),silent=TRUE)
       d <- try(data.table(d),silent=TRUE)
       d <- try(d[tmp,on="gsm"],silent=TRUE)
       d <- try(d[,.(gse,gsm,condition,target,title)],silent=TRUE)
       #d[condition=="none", factor:=""]
       id1 <- try(sum(is.na(d))>0,silent=TRUE)
       id2 <- any(class(d)%in%"try-error")
       j <- j+1
       print(d)
     }
    y1[[i]] <- d
    cat("iteration_j = ",j,"\n")
    cat("iteration_i = ",i,"\n")
}

y1 <- rbindlist(y1)
 
Y1 <- split(y1,by="gse")

options(width=240)
gse <- paste0("GSE",f[,gse])
url <- paste0("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=",gse)
design <- f[,design]
Y <- list()
 
for(i in 1:length(Y1))
{
    gsei <- toupper(names(Y1)[i])
    id <- match(gsei,gse)
    tmp <- list(gse=gse[id],design=design[id],url=url[id],samples=Y1[[i]])
    Y[[i]] <- tmp
}
sink("knock_sample.txt")
  print(Y)
sink()

save(y1,file="knock_sample.Rdata")
fwrite(y1,file="knock_sample.csv")



