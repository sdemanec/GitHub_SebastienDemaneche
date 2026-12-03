
path_file = paste ("./Data/Perc_of_vessels_complet_2025.csv",sep="")
path_file
TABLE2 <- read.csv(path_file,head=TRUE,sep=";",dec=".")
dim(TABLE2)
TABLE2 <- merge(TABLE2,REF_TRSC_ano,nby=c("Country_area"))
dim(TABLE2)
head(TABLE2)
dim(TABLE2)
colnames(TABLE2)
TABLE2 <- TABLE2[,c(38,2:37)]
colnames(TABLE2)
colnames(TABLE2)[1] <- "Country_area"
colnames(TABLE2)
table(TABLE2$Country_area)
table(TABLE2$Year_max)
table(TABLE2$Scientific_estimates)
table(TABLE2$LSF)

TABLE2$ind.sup <- "OUI"
dim(TABLE2)
TABLE2 <- TABLE2[order(TABLE2$ind.sup,TABLE2$Country_area),]
table(TABLE2$ind.sup)
unique(TABLE2[TABLE2$ind.sup == "NON",c("Country_area")])
unique(TABLE2[TABLE2$ind.sup == "OUI",c("Country_area")])

head(TABLE2)
colnames(TABLE2)
TABLE2_ACP3 <- TABLE2[,c(2,12,6:10,20,14:18,28,22:26,36,30:34)]
row.names(TABLE2_ACP3) <- TABLE2$Country_area
head(TABLE2_ACP3)
dim(TABLE2_ACP3)
