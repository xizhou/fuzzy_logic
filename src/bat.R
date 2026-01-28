cd /Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/bat

~/edirect/esearch -db pubmed -query '"Adipose Tissue, Brown"[MeSH Terms] AND UCP1 AND ("2010/01/01"[PDAT] : "2025/06/01"[PDAT])'| \
~/edirect/efetch -format xml > tmp.xml

cat tmp.xml| \
~/edirect/xtract -pattern PubmedArticle -tab "\t" -sep " " -element MedlineCitation/PMID ArticleTitle AbstractText > bat_raw.csv

###################################################################################################

dir <- "/Users/zhihaojin/Nutstore\ Files/.symlinks/Nutstore/fuzzy_logic/data/bat"
setwd(dir)
library(readr)
library(ollamar)
library(RJSONIO)
library(data.table)
f <- fread("bat_raw.csv",header=F,sep="\t",fill=T,quote="",col.names=c("pmid","ti","ab"))
f <- f[!ab=="",]
set.seed(100)
s <- sample(nrow(f),200)
f <- f[s,]
fwrite(f,file="bat_s200.csv",quote=F,sep="\t")

nr <- nrow(f)
y <- list()
options(width=240)

y1 <- list()
y2 <- list()
for(i in seq(nr))
{
 
    ab <- f[i,ab]
    ab <- gsub("\\'","",ab)
    x <- paste0("**abstract**:",ab)
    pmid <- f[i,pmid]
    promp <- read_file('prompt_bat.txt')
    cmd <- paste(x,promp,sep="\n")
    cmd <- paste0("ollama run qwen3:30b-a3b-m --keepalive 0 ","'",cmd,"'"," > out.txt")
    system(cmd)
    #Sys.sleep(1)
    d <- read_file('out.txt')
    d <- gsub(".*done thinking","",d)
    d <- gsub(".*```json(.*?)```.*","\\1",d)
    d <- fromJSON(d)
    d <- do.call("rbind",d)
    d <- data.table(pmid=pmid,d)
    print(d)
    y1[[i]] <- d
    y2[[i]] <- ab
    cat("iteration_i = ",i,"\n")
}
 
y1 <- rbindlist(y1)
y2 <- rbindlist(y2)
Y1 <- split(y1,by="pmid")
Y2 <- split(y2,by="pmid")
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
sink("out_bat.txt")
   print(Y)
sink()
save(y1,file="bat.Rdata")
fwrite(y1,file="bat.csv")
