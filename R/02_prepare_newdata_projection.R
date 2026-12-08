

##### Read Data to project on the PCA ref2020
path_file = paste ("./Data/New_Data/Perc_of_vessels_complet_2025.csv",sep="")
path_file
New_DATA <- read.csv(path_file,head=TRUE,sep=";",dec=".")
head(New_DATA)
dim(New_DATA)
colnames(New_DATA)

##### Anonymised countries - merge with "REF_TRSC_countriesano"
dim(New_DATA)
New_DATA <- merge(New_DATA,REF_TRSC_countriesano,nby=c("Country_area"))
dim(New_DATA)
head(New_DATA)
colnames(New_DATA)

##### Country_area_ano replaced Country_area
colnames(New_DATA)
dim(New_DATA)
New_DATA <- New_DATA[,c("Country_area_ano","Year","Year_max","Scientific_estimates","LSF",
                        "CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150","CL1_INA","CL1_ACT","CL1_nbvessels",
                        "CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150","CL2_INA","CL2_ACT","CL2_nbvessels",
                        "CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150","CL3_INA","CL3_ACT","CL3_nbvessels",
                        "CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150","CL4_INA","CL4_ACT","CL4_nbvessels")]
New_DATA <- New_DATA[order(New_DATA$Country_area_ano),]
head(New_DATA)
dim(New_DATA)
colnames(New_DATA)

#colnames(TABLE2)
#colnames(TABLE2)[1] <- "Country_area"
#colnames(TABLE2)

table(New_DATA$Country_area_ano)
table(New_DATA$Year_max)
table(New_DATA$Scientific_estimates)
table(New_DATA$LSF)

#TABLE2$ind.sup <- "OUI"
#dim(TABLE2)
#TABLE2 <- TABLE2[order(TABLE2$ind.sup,TABLE2$Country_area),]
#table(TABLE2$ind.sup)
#unique(TABLE2[TABLE2$ind.sup == "NON",c("Country_area")])
#unique(TABLE2[TABLE2$ind.sup == "OUI",c("Country_area")])

####  SELECTION OF VARIABLES for the Principal Component Analysis - New_DATA
head(New_DATA)
colnames(New_DATA)
New_DATA_PCA <- New_DATA[,c("Year",
                            "CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
                            "CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
                            "CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
                            "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")]
row.names(New_DATA_PCA) <- New_DATA$Country_area_ano
head(New_DATA_PCA)
dim(New_DATA_PCA)
