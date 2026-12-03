
path_file = paste ("./Data/Ref_Transcoding_Countriesanonymised.csv",sep="")
path_file
REF_TRSC_ano <- read.csv(path_file,head=TRUE,sep=";",dec=".")
head(REF_TRSC_ano)
dim(REF_TRSC_ano)
table(REF_TRSC_ano$Country_area)
table(REF_TRSC_ano$Country_area_ano)
table(REF_TRSC_ano$Country_area_clust)
