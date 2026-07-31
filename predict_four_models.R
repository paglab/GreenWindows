this_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])
base <- dirname(normalizePath(this_file))
.libPaths(c(normalizePath(file.path(base,"..","r-library"),mustWork=FALSE),.libPaths()))
args <- commandArgs(trailingOnly=TRUE)
if(length(args)<3) stop("Usage: Rscript predict_four_models.R MODEL input.csv output.csv")
model_name<-args[1]; input<-args[2]; output<-args[3]
d<-read.csv(input,check.names=FALSE)
if(model_name %in% c("satellite","satellite_prosail")){
  suppressPackageStartupMessages(library(pls))
  f<-if(model_name=="satellite") "sentinel2_raw_pls.rds" else "sentinel2_prosail_pro_pls.rds"
  m<-readRDS(file.path(base,"models",f))
  pred<-as.vector(predict(m,newdata=d,ncomp=4))
} else {
  suppressPackageStartupMessages(library(h2o))
  h2o.init(nthreads=2,max_mem_size="2G",strict_version_check=FALSE)
  pattern<-if(model_name=="leaf") "^GBM_3_" else "^GLM_1_"
  candidates<-list.files(file.path(base,"models"),full.names=TRUE)
  path<-candidates[grepl(pattern,basename(candidates))][1]
  if(is.na(path)) stop("H2O model file not found")
  m<-h2o.loadModel(path)
  pred<-as.data.frame(h2o.predict(m,as.h2o(d)))$predict
  h2o.shutdown(prompt=FALSE)
}
d$Nitrate_prediction<-pred
write.csv(d,output,row.names=FALSE)
