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
library(R.utils)
library(quanteda)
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


#S <- c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,19,24,27,31,36,46,53,70,74,83,92)
y1 <- list()
y2 <- list()
for(i in seq(nr))
{
 
    x <- y[[i]]$x
    design <- y[[i]]$design
    gse <- y[[i]]$gse
    tmp <- data.table(gsm=x$gsm,title=x$title,gse=gse) 
    s <- design
    s <- gsub("\\'","",s)
    s <- gsub("design","**design**",s)
    promp <- read_file('prompt_knock.txt')
    cmd <- paste(s,promp,sep="\n")
    cmd <- paste0("ollama run qwen3:30b-a3b-m --keepalive 0 ","'",cmd,"'"," > out.txt")
    system(cmd)
    #Sys.sleep(1)
    d <- read_file('out.txt')
    d <- gsub(".*done thinking","",d)
    d <- gsub(".*```json(.*?)```.*","\\1",d)
    d <- fromJSON(d)
    d <- do.call("rbind",d)
    d <- data.table(gse=gse,d)
    print(d)
    print(tmp)
    y1[[i]] <- d
    y2[[i]] <- tmp
    cat("iteration_i = ",i,"\n")
}
 
y1 <- rbindlist(y1)
y2 <- rbindlist(y2)
Y1 <- split(y1,by="gse")
Y2 <- split(y2,by="gse")
options(width=240)
gse <- paste0("GSE",f[,gse])
url <- paste0("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=",gse)
design <- f[,design]
Y <- list()
 
for(i in 1:length(Y1))
{
    gsei <- toupper(names(Y1)[i])
    id <- match(gsei,gse)
    tmp <- list(gse=gse[id],design=design[id],url=url[id],samples=Y2[[i]],result=Y1[[i]])
    Y[[i]] <- tmp
}
sink("out_knock.txt")
   print(Y)
sink()
save(y1,file="knock.Rdata")
fwrite(y1,file="knock.csv")
