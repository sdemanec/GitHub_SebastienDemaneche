

#### Read Data reference 2020
path_file = paste ("./Data/Data_ref2020/Perc_of_vessels_complet_basisData2020.csv",sep="")
path_file
DATA_ref2020 <- read.csv(path_file,head=TRUE,sep=";",dec=".")
head(DATA_ref2020)
dim(DATA_ref2020)
colnames(DATA_ref2020)

##### Anonymised countries - merge with "REF_TRSC_countriesano"
dim(DATA_ref2020)
DATA_ref2020 <- merge(DATA_ref2020,REF_TRSC_countriesano,by=c("Country_area"))
dim(DATA_ref2020)
head(DATA_ref2020)
colnames(DATA_ref2020)

##### Country_area_ano replaced Country_area
colnames(DATA_ref2020)
dim(DATA_ref2020)
DATA_ref2020 <- DATA_ref2020[,c("Country_area_ano","Year","Year_max","Scientific_estimates","LSF",
                                "CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150","CL1_INA","CL1_ACT","CL1_nbvessels",
                                "CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150","CL2_INA","CL2_ACT","CL2_nbvessels",
                                "CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150","CL3_INA","CL3_ACT","CL3_nbvessels",
                                "CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150","CL4_INA","CL4_ACT","CL4_nbvessels")]
DATA_ref2020 <- DATA_ref2020[order(DATA_ref2020$Country_area_ano),]
head(DATA_ref2020)
dim(DATA_ref2020)
colnames(DATA_ref2020)

#colnames(TABLE)[1] <- "Country_area"
#colnames(TABLE)
#head(TABLE)
#dim(TABLE)

table(DATA_ref2020$Country_area_ano)
table(DATA_ref2020$Year_max)
table(DATA_ref2020$Scientific_estimates)
table(DATA_ref2020$LSF)

#head(TABLE)
#table(TABLE$ind.sup)
#unique(TABLE[TABLE$ind.sup == "NON",c("Country_area")])
#unique(TABLE[TABLE$ind.sup == "OUI",c("Country_area")])

####  SELECTION OF VARIABLES for the Principal Component Analysis - DATA_ref2020_ACP
head(DATA_ref2020)
colnames(DATA_ref2020)
DATA_ref2020_PCA <- DATA_ref2020[,c("Year",
                                    "CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
                                    "CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
                                    "CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
                                    "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")]
row.names(DATA_ref2020_PCA) <- DATA_ref2020$Country_area_ano
head(DATA_ref2020_PCA)
dim(DATA_ref2020_PCA)
