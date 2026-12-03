
path_file = paste ("./Data/Perc_of_vessels_complet_basisData2020.csv",sep="")
path_file
TABLE <- read.csv(path_file,head=TRUE,sep=";",dec=".")
dim(TABLE)
TABLE <- merge(TABLE,REF_TRSC_ano,nby=c("Country_area"))
dim(TABLE)
colnames(TABLE)
TABLE <- TABLE[,c(38,2:37)]
colnames(TABLE)
colnames(TABLE)[1] <- "Country_area"
colnames(TABLE)
head(TABLE)
dim(TABLE)
table(TABLE$Country_area)
table(TABLE$Year_max)
table(TABLE$Scientific_estimates)
table(TABLE$LSF)

TABLE$ind.sup <- "NON"
dim(TABLE)
head(TABLE)
TABLE <- TABLE[order(TABLE$ind.sup,TABLE$Country_area),]
table(TABLE$ind.sup)
unique(TABLE[TABLE$ind.sup == "NON",c("Country_area")])
unique(TABLE[TABLE$ind.sup == "OUI",c("Country_area")])

head(TABLE)
colnames(TABLE)
TABLE_ACP3 <- TABLE[,c(2,12,6:10,20,14:18,28,22:26,36,30:34)]
row.names(TABLE_ACP3) <- TABLE$Country_area
head(TABLE_ACP3)
dim(TABLE_ACP3)
