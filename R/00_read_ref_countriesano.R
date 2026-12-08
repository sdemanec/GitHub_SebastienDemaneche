

#### Read reference file for anonymised countries
path_file = paste ("./Data/Ref_Countriesanonymised/Ref_Transcoding_Countriesanonymised.csv",sep="")
path_file
REF_TRSC_countriesano <- read.csv(path_file,head=TRUE,sep=";",dec=".")
head(REF_TRSC_countriesano)
dim(REF_TRSC_countriesano)
table(REF_TRSC_countriesano$Country_area)
table(REF_TRSC_countriesano$Country_area_ano)
