################################################################################################################
# Auteur: Sebastien Demaneche
# COMPLEMENT MULTIVARIATE ANALYSIS 2025 - assess the evolving position of "country*area"
# Version 20251105
################################################################################################################

getwd()          #Nom du r?pertoire de travail de R
dir()              #Liste des fichiers du r?pertoire
rm(list = ls())    #Commande permettant d'effacer tous les variables
graphics.off()	 #Efface tous les graphics en memoire

path = "C:/Sebastien/Dossiers_courant/_WGCATCH_20151105/2025/QUESTIONNAIRES_ANSWERS/Analysis_2020/2025 revision of the multivariate analysis"
setwd(path)

memory.limit(size = 100000)
memory.limit()
library (lubridate)
cleanMem <- function(n=10) { for (i in 1:n) gc() }
getwd()

#----------------------------------------------------------------------------#
#     LECTURE TABLE % - data from 2020 - basis for Multivariate analysis     #
#     + LECTURE TABLE % NEW data from 2025 - to compare with other data      #
#----------------------------------------------------------------------------#

path_file = paste ("./REF_TRANSCODAGE_Countriesanonymised.csv",sep="")
path_file
REF_TRSC_ano <- read.csv(path_file,head=TRUE,sep=";",dec=".")
head(REF_TRSC_ano)
dim(REF_TRSC_ano)
table(REF_TRSC_ano$Country_area)
table(REF_TRSC_ano$Country_area_ano)
table(REF_TRSC_ano$Country_area_clust)


path_file = paste ("./Perc_of_vessels_complet_basisData2020.csv",sep="")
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

path_file = paste ("./Perc_of_vessels_complet_2025.csv",sep="")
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

TABLE$ind.sup <- "NON"
TABLE2$ind.sup <- "OUI"
dim(TABLE)
dim(TABLE2)
TABLE <- rbind(TABLE,TABLE2)
dim(TABLE)
head(TABLE)
#TABLE[TABLE$Year_max == "NON",]$ind.sup <- "OUI"
#TABLE[TABLE$Scientific_estimates == "OUI",]$ind.sup <- "OUI"
#TABLE[TABLE$LSF == "OUI",]$ind.sup <- "OUI"
TABLE <- TABLE[order(TABLE$ind.sup,TABLE$Country_area),]
table(TABLE$ind.sup)
unique(TABLE[TABLE$ind.sup == "NON",c("Country_area")])
unique(TABLE[TABLE$ind.sup == "OUI",c("Country_area")])

#TABLE$Country_AREA <- paste(TABLE$Country_code, TABLE$Area,sep="_")
#head(TABLE)
#row.names(TABLE) <- TABLE$Country_AREA

# ################# PCA1
# head(TABLE)
# colnames(TABLE)
# TABLE_ACP1 <- TABLE[,c(2,12,20,28,36)]
# row.names(TABLE_ACP1) <- TABLE_ACP1$Country_area
# head(TABLE_ACP1)
# dim(TABLE_ACP1)
# 
# library(FactoMineR)
# library(factoextra)
# res.pca_TABLE1 = PCA(TABLE_ACP1,scale.unit=F,ncp=5,graph=T,quali.sup=c(1),ind.sup=c(33:92))
# Table1_ACP <- data.frame(res.pca_TABLE1$var$cor)
# head(Table1_ACP)
# Table1_ACP[order(-Table1_ACP$Dim.1),]
# Table1_ACP[order(-Table1_ACP$Dim.2),]
# res.pca_TABLE1$eig
# res.hcpc_TABLE1 = HCPC(res.pca_TABLE1)
# res.hcpc_TABLE1$desc.var
# plot.PCA(res.pca_TABLE1, axes=c(1,2), choix="var",lim.cos2.var = 0.1)
# plot.PCA(res.pca_TABLE1, axes=c(1,2), choix="ind",lim.cos2.var = 0.1)
# plot(res.hcpc_TABLE1,axes=c(1,2),choice="map",draw.tree=FALSE)
# 
# fviz_cluster(res.hcpc_TABLE1,
#              repel = TRUE,            # Evite le chevauchement des textes
#              show.clust.cent = TRUE, # Montre le centre des clusters
#              #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
#              palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                          "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
#              ggtheme = theme_minimal(),
#              main = "Factor map"
# )
# 
# fviz_dend(res.hcpc_TABLE1, 
#           cex = 0.7,                     # Taille du text
#           #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
#           palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                       "#25FDE9", "#DF73FF", "#9E9E9E"),
#           rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
#           rect_border = c("#000000"),           # Couleur du rectangle
#           labels_track_height = 500      # Augment l'espace pour le texte
# )
# 
# #########################################################################################
# 
# ################# PCA2
# head(TABLE)
# colnames(TABLE)
# TABLE_ACP2 <- TABLE[,c(2,6:10,14:18,22:26,30:34)]
# row.names(TABLE_ACP2) <- TABLE_ACP2$Country_area
# head(TABLE_ACP2)
# dim(TABLE_ACP2)
# 
# library(FactoMineR)
# library(factoextra)
# res.pca_TABLE2 = PCA(TABLE_ACP2,scale.unit=F,ncp=5,graph=T,quali.sup=c(1),ind.sup=c(33:92))
# Table2_ACP <- data.frame(res.pca_TABLE2$var$cor)
# head(Table2_ACP)
# Table2_ACP[order(-Table2_ACP$Dim.1),]
# Table2_ACP[order(-Table2_ACP$Dim.2),]
# Table2_ACP[order(-Table2_ACP$Dim.3),]
# res.pca_TABLE2$eig
# res.hcpc_TABLE2 = HCPC(res.pca_TABLE2)
# res.hcpc_TABLE2$desc.var
# plot.PCA(res.pca_TABLE2, axes=c(1,2), choix="var",lim.cos2.var = 0.1)
# plot.PCA(res.pca_TABLE2, axes=c(1,3), choix="var",lim.cos2.var = 0.1)
# plot.PCA(res.pca_TABLE2, axes=c(1,2), choix="ind",lim.cos2.var = 0.1)
# plot(res.hcpc_TABLE2,axes=c(1,2),choice="map",draw.tree=FALSE)
# plot(res.hcpc_TABLE2,axes=c(1,3),choice="map",draw.tree=FALSE)
# 
# fviz_cluster(res.hcpc_TABLE2,
#              repel = TRUE,            # Evite le chevauchement des textes
#              show.clust.cent = TRUE, # Montre le centre des clusters
#              #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
#              palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                          "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
#              ggtheme = theme_minimal(),
#              main = "Factor map"
# )
# 
# fviz_dend(res.hcpc_TABLE2, 
#           cex = 0.7,                     # Taille du text
#           #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
#           palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                       "#25FDE9", "#DF73FF", "#9E9E9E"),
#           rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
#           rect_border = c("#000000"),           # Couleur du rectangle
#           labels_track_height = 500      # Augment l'espace pour le texte
# )
# 
# #########################################################################################

################# PCA3
head(TABLE)
colnames(TABLE)
TABLE_ACP3 <- TABLE[,c(2,12,6:10,20,14:18,28,22:26,36,30:34)]
row.names(TABLE_ACP3) <- TABLE$Country_area
head(TABLE_ACP3)
dim(TABLE_ACP3)

library(FactoMineR)
library(factoextra)
library(ggforce)
res.pca_TABLE3 = PCA(TABLE_ACP3,scale.unit=F,ncp=5,graph=T,quali.sup=c(1),ind.sup=c(33:dim(TABLE_ACP3)[1]))
fviz_pca_var(res.pca_TABLE3,
             title = "Variables factor map (PCA)")

Table3_ACP <- data.frame(res.pca_TABLE3$var$cor)
head(Table3_ACP)
Table3_ACP[order(-Table3_ACP$Dim.1),]
Table3_ACP[order(-Table3_ACP$Dim.2),]
Table3_ACP[order(-Table3_ACP$Dim.3),]
res.pca_TABLE3$eig
#res.hcpc_TABLE3 = HCPC(res.pca_TABLE3)
# ANALYSE MULTIVARIEE FIXEE A 7 GROUPES EN 2020
res.hcpc_TABLE3 = HCPC(res.pca_TABLE3,nb.clust = 7)
res.hcpc_TABLE3$desc.var
plot.PCA(res.pca_TABLE3, axes=c(1,2), choix="var",lim.cos2.var = 0.02)
plot.PCA(res.pca_TABLE3, axes=c(1,3), choix="var",lim.cos2.var = 0)
plot.PCA(res.pca_TABLE3, axes=c(1,2), choix="ind",lim.cos2.var = 0)
plot(res.hcpc_TABLE3,axes=c(1,2),choice="map",draw.tree=FALSE)
plot(res.hcpc_TABLE3,axes=c(1,3),choice="map",draw.tree=FALSE)

fviz_cluster(res.hcpc_TABLE3,
             repel = TRUE,            # Evite le chevauchement des textes
             show.clust.cent = TRUE, # Montre le centre des clusters
             #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
             palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                         "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
             ggtheme = theme_minimal(),
             main = "Cluster map"
)

#Calculs de COORD avec le centre
COORD <- res.hcpc_TABLE3$call$X
library(data.table)
INTER <- data.table(COORD)
table(INTER$clust)
COORD_clust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                           Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
COORD_clust <- COORD_clust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
COORD_clust <- data.frame(COORD_clust)
COORD_clust <- COORD_clust[order(COORD_clust$clust),]
dim(COORD_clust)
COORD_clust
table(COORD_clust$clust)
COORD_clust$clust <- as.character(COORD_clust$clust)
table(COORD_clust$clust)
# COORD_clust[COORD_clust$clust == "1",]$clust <- "1c"
# COORD_clust[COORD_clust$clust == "2",]$clust <- "2c"
# COORD_clust[COORD_clust$clust == "3",]$clust <- "3c"
# COORD_clust[COORD_clust$clust == "4",]$clust <- "4c"
# COORD_clust[COORD_clust$clust == "5",]$clust <- "5c"
# COORD_clust[COORD_clust$clust == "6",]$clust <- "6c"
# COORD_clust[COORD_clust$clust == "7",]$clust <- "7c"
table(COORD_clust$clust)
colnames(COORD)
colnames(COORD_clust)
head(COORD)
inter <- row.names(COORD)
COORD <- as.data.frame(COORD[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD) <- inter
head(COORD)
COORD_clust
inter <- COORD_clust$clust
COORD_clust <- as.data.frame(COORD_clust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD_clust)<-inter
COORD_clust

COORDc <- rbind(COORD,COORD_clust)
head(COORDc)
COORDc <- COORDc[order(COORDc$clust),]
table(COORDc$clust)

ggpubr::show_point_shapes() 
p <- ggpubr::ggscatter(COORDc, "Dim.1", "Dim.2", 
                       color="clust", size = 5, 
                       palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E"), 
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORDc), 
                       font.label = 12, repel = TRUE, 
                       ellipse = FALSE, ellipse.type = "convex", 
                       ellipse.alpha = 0.2, ellipse.level = 0.95, 
                       mean.point=FALSE, 
                       main = "Clusters map init", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)", 
                       ggtheme = theme_minimal() ) 
p <- p + 
  geom_mark_hull(
    data = COORD,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust), 
    concavity = 4,
    expand = unit(2, "mm"),
    alpha = 0.15, 
    linewidth = 0.05,
    show.legend = FALSE
    ) + 
  scale_shape_manual(values = c(1,2,3,4,5,6,7)) + 
  coord_cartesian( 
    xlim = c(-125, 100), 
    ylim = c(-80, 100))
p

# ggpubr::show_point_shapes() 
# p <- ggpubr::ggscatter(COORDc, "Dim.1", "Dim.2", 
#                        color="clust", size = 5, 
#                        palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E"), 
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(COORDc), 
#                        font.label = 12, repel = TRUE, 
#                        ellipse = FALSE, ellipse.type = "convex", 
#                        ellipse.alpha = 0.2, ellipse.level = 0.95, 
#                        mean.point=FALSE, 
#                        main = "Clusters map init", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)", 
#                        ggtheme = theme_minimal() ) 
# p <- p + 
#   stat_ellipse(
#     data = COORD,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     type="norm",
#     level = 0.95,
#     alpha = 0.15, 
#     geom = "polygon",
#     show.legend = FALSE
#   ) + 
#   scale_shape_manual(values = c(1,2,3,4,5,6,7)) + 
#   coord_cartesian( 
#     xlim = c(-125, 100), 
#     ylim = c(-80, 100))
# p

# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(COORD, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E",
#                                    "#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(COORD),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Factor map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust),
#     alpha = 0.15,
#     color = NA
#   ) + 
#   scale_color_manual(
#     values = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                "#25FDE9", "#DF73FF", "#9E9E9E",
#                "#000000", "#FF0000", "#00FF00", "#0000FF",
#                "#25FDE9", "#DF73FF", "#9E9E9E"),
#     breaks = c("1","2","3","4","5","6","7")
#   ) +
#   scale_shape_manual(values = c(1,2,3,4,5,6,7,1,2,3,4,5,6,7),
#                      breaks= c("1","2","3","4","5","6","7")) +
# 
#   coord_cartesian(
#     xlim = c(-125, 100),
#     ylim = c(-60, 80))
# p
# 
# scale_fill_manual(
#   values = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#              "#25FDE9", "#DF73FF", "#9E9E9E",
#              "#000000", "#FF0000", "#00FF00", "#0000FF",
#              "#25FDE9", "#DF73FF", "#9E9E9E"),
#   breaks = c("1","2","3","4","5","6","7"),
#   guide = "none"
# ) +

fviz_dend(res.hcpc_TABLE3, 
          cex = 0.7,                     # Taille du text
          #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
          palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                      "#25FDE9", "#DF73FF", "#9E9E9E"),
          rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
          rect_border = c("#000000"),           # Couleur du rectangle
          labels_track_height = 500      # Augment l'espace pour le texte
)

#########################################################################################

head(res.pca_TABLE3$ind.sup$coord)
dim(res.pca_TABLE3$ind.sup$coord)

# head(res.pca_TABLE3$ind$coord)
# dim(res.pca_TABLE3$ind$coord)
# a <- as.data.frame(res.pca_TABLE3$ind$coord)
# a[order(a$Dim.1),]
# a[order(a$Dim.2),]
# rm(a)
# cleanMem()

head(res.hcpc_TABLE3$call$X)
dim(res.hcpc_TABLE3$call$X)

head(REF_TRSC_ano)
REF_TRSC_ano <- REF_TRSC_ano[,c("Country_area_ano","Country_area_clust")]
colnames(REF_TRSC_ano) <- c("Country_area","Country_area_clust")
head(REF_TRSC_ano)

COORD_BASE_DATA <- res.hcpc_TABLE3$call$X
head(COORD_BASE_DATA)
COORD_BASE_DATA$Country_area<-row.names(COORD_BASE_DATA)
head(COORD_BASE_DATA)
COORD_BASE_DATA <- merge(COORD_BASE_DATA,REF_TRSC_ano,by=c("Country_area"))
head(COORD_BASE_DATA)
table(COORD_BASE_DATA$clust)

library(data.table)
INTER <- data.table(COORD_BASE_DATA)
COORD_clust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                        Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
#### SPECIFIQUE C8_MBS
INTER <- COORD_clust[COORD_clust$clust %in% c("C8_MBS_S1","C8_MBS_S2"),]

COORD_clust <- COORD_clust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
COORD_clust <- data.frame(COORD_clust)
COORD_clust <- COORD_clust[order(COORD_clust$clust),]

#### SPECIFIQUE C8_MBS
INTER <- COORD_clust[COORD_clust$clust %in% c("7","3"),]
head(INTER)
INTER$clust <- "7-3"
head(INTER)
INTER <- data.table(INTER)
INTER <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                                  Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),by=clust]
INTER
INTER <- data.frame(INTER)
INTER
INTER <- INTER[,c(2:6,1)]
colnames(INTER)
colnames(COORD_clust)
dim(COORD_clust)
COORD_clust <- rbind(COORD_clust,INTER)
dim(COORD_clust)
COORD_clust
COORD_clust$clust <- as.character(COORD_clust$clust)
table(COORD_clust$clust)
# COORD_clust[COORD_clust$clust == "1",]$clust <- "1c"
# COORD_clust[COORD_clust$clust == "2",]$clust <- "2c"
# COORD_clust[COORD_clust$clust == "3",]$clust <- "3c"
# COORD_clust[COORD_clust$clust == "4",]$clust <- "4c"
# COORD_clust[COORD_clust$clust == "5",]$clust <- "5c"
# COORD_clust[COORD_clust$clust == "6",]$clust <- "6c"
# COORD_clust[COORD_clust$clust == "7",]$clust <- "7c"
# COORD_clust[COORD_clust$clust == "7-3",]$clust <- "7-3c"
table(COORD_clust$clust)

COORD_indsup <- data.frame(res.pca_TABLE3$ind.sup$coord)
head(COORD_indsup)
COORD_indsup$Country_area <- row.names(COORD_indsup)
head(COORD_indsup)
COORD_indsup <- merge(COORD_indsup,REF_TRSC_ano,by=c("Country_area"))
head(COORD_indsup)
INTER <- COORD_BASE_DATA[,c("Country_area_clust","clust")]
head(INTER)
INTER <- unique(INTER)
COORD_indsup <- merge(COORD_indsup,INTER,by=c("Country_area_clust"),all.x=TRUE)
head(COORD_indsup)
COORD_indsup$clust <- as.character(COORD_indsup$clust)
INTER[INTER$Country_area_clust %in% c("C8_MBS_S1","C8_MBS_S2"),]
COORD_indsup[is.na(COORD_indsup$clust),]
COORD_indsup[COORD_indsup$Country_area_clust == "C8_MBS",]$clust <- "7-3"
COORD_indsup[is.na(COORD_indsup$clust),]$clust <- "X"
table(COORD_indsup$clust)
COORD_indsup[COORD_indsup$clust == "1",]$clust <- "1new"
COORD_indsup[COORD_indsup$clust == "2",]$clust <- "2new"
COORD_indsup[COORD_indsup$clust == "3",]$clust <- "3new"
COORD_indsup[COORD_indsup$clust == "4",]$clust <- "4new"
COORD_indsup[COORD_indsup$clust == "5",]$clust <- "5new"
#COORD_indsup[COORD_indsup$clust == "6",]$clust <- "6new"
COORD_indsup[COORD_indsup$clust == "7",]$clust <- "7new"
COORD_indsup[COORD_indsup$clust == "7-3",]$clust <- "7-3new"
COORD_indsup <- COORD_indsup[COORD_indsup$clust != "X",]
head(COORD_indsup)

library(data.table)
INTER <- data.table(COORD_indsup)
table(INTER$clust)
COORD_clustnew <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                        Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
COORD_clustnew <- COORD_clustnew[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
COORD_clustnew <- data.frame(COORD_clustnew)
COORD_clustnew <- COORD_clustnew[order(COORD_clustnew$clust),]
dim(COORD_clustnew)
COORD_clustnew
table(COORD_clustnew$clust)
# COORD_clustnew[COORD_clustnew$clust == "1new",]$clust <- "1newc"
# COORD_clustnew[COORD_clustnew$clust == "2new",]$clust <- "2newc"
# COORD_clustnew[COORD_clustnew$clust == "3new",]$clust <- "3newc"
# COORD_clustnew[COORD_clustnew$clust == "4new",]$clust <- "4newc"
# COORD_clustnew[COORD_clustnew$clust == "5new",]$clust <- "5newc"
# #COORD_clustnew[COORD_clustnew$clust == "6new",]$clust <- "6newc"
# COORD_clustnew[COORD_clustnew$clust == "7new",]$clust <- "7newc"
# COORD_clustnew[COORD_clustnew$clust == "7-3new",]$clust <- "7-3newc"
table(COORD_clustnew$clust)
head(COORD_clustnew)

colnames(COORD_BASE_DATA)
colnames(COORD_clust)
colnames(COORD_clustnew)
colnames(COORD_indsup)

head(COORD_BASE_DATA)
inter <- COORD_BASE_DATA$Country_area
COORD_BASE_DATA <- as.data.frame(COORD_BASE_DATA[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD_BASE_DATA) <- inter
head(COORD_BASE_DATA)

COORD_clust
inter <- COORD_clust$clust
COORD_clust <- as.data.frame(COORD_clust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD_clust)<-inter
COORD_clust

#COORD_indsup <- unique(COORD_indsup)
head(COORD_indsup)
inter <- COORD_indsup$Country_area
COORD_indsup <- as.data.frame(COORD_indsup[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD_indsup) <- inter
head(COORD_indsup)

COORD_clustnew
inter <- COORD_clustnew$clust
COORD_clustnew <- as.data.frame(COORD_clustnew[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(COORD_clustnew)<-inter
COORD_clustnew

COORD <- rbind(COORD_BASE_DATA,COORD_clust,COORD_indsup,COORD_clustnew)
head(COORD)
table(COORD$clust)
COORD <- COORD[order(COORD$clust),]
head(COORD)
table(COORD$clust)

COORDc <- rbind(COORD_BASE_DATA,COORD_clust[COORD_clust$clust == "7-3",],COORD_indsup)
head(COORDc)
table(COORDc$clust)
COORDc <- COORDc[order(COORDc$clust),]
head(COORDc)
table(COORDc$clust)

#333333","#CC3333","#33CC33","#3333CC","#33C9C0","#888888", "#6F866F"

ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E", "#7E997E",
                                   "#404040","#B22222","#228B22","#1F3A93","#168A8A","#666666", "#566B45"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters map init & new", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = COORDc,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend = FALSE
) + 
  scale_shape_manual(values = c(1,2,3,4,5,6,7,8,
                                1,2,3,4,5,7,8)) +
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p

COORD1 <- COORD[COORD$clust %in% c("1","1new"),]
COORD1c <- COORDc[COORDc$clust %in% c("1","1new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD1, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#000000","#404040"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD1),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters1 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD1c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend = FALSE
  ) + 
  scale_shape_manual(values = c(1,1)) +
  coord_cartesian(
    xlim = c(-125,0),
    ylim = c(-80,100))
p

COORD2 <- COORD[COORD$clust %in% c("2","2new"),]
COORD2c <- COORDc[COORDc$clust %in% c("2","2new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD2, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#FF0000","#B22222"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD2),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters2 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD2c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust, color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(2,2)) +
  coord_cartesian(
    xlim = c(-125,0),
    ylim = c(-80,100))
p
#33CC33

COORD3 <- COORD[COORD$clust %in% c("3","3new"),]
COORD3c <- COORDc[COORDc$clust %in% c("3","3new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD3, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#00FF00","#228B22"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD3),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters3 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD3c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(3,3))+
  coord_cartesian(
    xlim = c(-75,50),
    ylim = c(-40,60))
p

COORD4 <- COORD[COORD$clust %in% c("4","4new"),]
COORD4c <- COORDc[COORDc$clust %in% c("4","4new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD4, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#0000FF","#1F3A93"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD4),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters4 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD4c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(4,4))+
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p


COORD5 <- COORD[COORD$clust %in% c("5","5new"),]
COORD5c <- COORDc[COORDc$clust %in% c("5","5new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD5, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#25FDE9","#168A8A"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD5),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters5 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD5c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
        concavity = 4,
        expand = unit(2,"mm"),
        alpha = 0.15,
        linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(5,5))+
  coord_cartesian(
    xlim = c(-100,80),
    ylim = c(0,100))
p

COORD6 <- COORD[COORD$clust %in% c("6","6new"),]
COORD6c <- COORDc[COORDc$clust %in% c("6","6new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD6, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#DF73FF","#DF73FF"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD6),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters6 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = COORD6c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(6,6))+
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p

COORD7 <- COORD[COORD$clust %in% c("7","7new"),]
COORD7c <- COORDc[COORDc$clust %in% c("7","7new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD7, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#9E9E9E","#666666"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD7),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters7 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = COORD7c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(7,7))+
  coord_cartesian(
    xlim = c(0,100),
    ylim = c(-40,60))
p


COORD73 <- COORD[COORD$clust %in% c("7-3","7-3new"),]
COORD73c <- COORDc[COORDc$clust %in% c("7-3","7-3new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD73, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#7E997E","#566B45"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD73),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters 7&3 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = COORD73c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(8,8)) +
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-60,80))
p

COORD37 <- COORD[COORD$clust %in% c("3","3new","7","7new"),]
COORD37c <- COORDc[COORDc$clust %in% c("3","3new","7","7new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(COORD37, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#00FF00","#9E9E9E","#228B22","#666666"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(COORD37),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters 3&7 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=COORD37c,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(3,7,3,7))+
  coord_cartesian(
    xlim = c(-75,100),
    ylim = c(-40,60))
p

getwd()
save.image("sauv_20260709.RData")


########################   FAIRE UNE CARTE AVEC LES COORDONNEES DES CLUSTERS + LES COORDONNEESS DES INDIVIDUS et avec
########################  A FAIRE ET COMPARER LA POSITION DES EMS AU FIL DES ANNEES 
########################  A FAIRE A FAIRE ...

# res.hcpc_TABLE3$call$X[which(res.hcpc_TABLE3$call$X$clust=="1"),]
# 
# CLUST1 <- COORD[c("GBR_SSF_NAO_GGY_2023","GBR_SSF_NAO_JEY_2023","GRC_SSF_MBS_NGI_2023","FRA_SSF_OFR_GF_2023"),]
# 
# COORD$clust <- "supp"
# head(COORD)
# row.names(COORD)
# 
# COORD_LSF <- COORD[c(1,3,5,7,9,11,12,14,15,16,22,27,32,35,37,38,39,40,42,44,46,48,50,52,54,56,57,58,60),]
# COORD_LSF$clust <- "LSF"
# row.names(COORD_LSF)
# 
# COORD_sc <- COORD[c(19,21,24,26,29,31,34,47),]
# COORD_sc$clust <- "scientific"
# row.names(COORD_sc)


# inter <- data.frame(res.hcpc_TABLE3$call$X)
# colnames(inter)
# head(inter)
# row.names(inter)
# COORD_sc_init <- inter[c(3,4,5,7,10,13,24,27),]
# head(COORD_sc_init)
# row.names(COORD_sc_init)
# 
# dim(COORD_LSF)
# dim(COORD_clust)
# colnames(COORD_LSF)
# colnames(COORD_clust)
# COORD_LSF <- rbind(COORD_LSF,COORD_clust)
# dim(COORD_LSF)
# colnames(COORD_LSF)
# COORD_LSF <- COORD_LSF[order(COORD_LSF$clust),]
# COORD_LSF
# 
# dim(COORD_sc)
# dim(COORD_clust)
# dim(COORD_sc_init)
# colnames(COORD_sc)
# colnames(COORD_clust)
# colnames(COORD_sc_init)
# COORD_sc <- rbind(COORD_sc,COORD_sc_init)
# COORD_sc <- rbind(COORD_sc,COORD_clust)
# dim(COORD_sc)
# colnames(COORD_sc)
# COORD_sc <- COORD_sc[order(COORD_sc$clust),]
# COORD_sc

# library(ggplot2)
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(COORD_LSF, "Dim.1", "Dim.2",
#                        color="clust", size = 3, palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),  
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(COORD_LSF),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=TRUE,
#                        main = "Factor map", xlab = "Axis 1", ylab = "Axis 2",
#                        ggtheme = theme_minimal()
# )
# p <- p + scale_shape_manual(values = c(1,2,3,4,5,6,7,8))
# p
# 
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(COORD_sc, "Dim.1", "Dim.2",
#                        color="clust", size = 5, palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),  
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(COORD_sc),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Factor map", xlab = "Axis 1", ylab = "Axis 2",
#                        ggtheme = theme_minimal()
# )
# p <- p + scale_shape_manual(values = c(1,2,3,4,5,6,7,8))
# p

# library(ggplot2)
# cbp1 <- c("#000000", "#FF0000", "#00FF00", "#0000FF",
#           "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606")
# ggplot(COORD) +
#   aes(x = Dim.1, y = Dim.2, colour = clust) +
#   scale_colour_manual(values=cbp1) +
#   geom_text(label=rownames(COORD)) +
#   theme_minimal() +
#   geom_point(size=1, shape=10,alpha=0.9) +
#   xlab("Axis 1") +
#   ylab("Axis 2") +
#   labs(size = "Cluster", colour = "Cluster")
#
# fviz_cluster <- function(object, data = NULL, choose.vars = NULL, stand = TRUE, 
#                          axes = c(1, 2),
#                          geom = c("point", "text"), repel = FALSE,
#                          show.clust.cent = TRUE,
#                          ellipse = TRUE, ellipse.type = "convex", ellipse.level = 0.95,
#                          ellipse.alpha = 0.2,
#                          shape = NULL, pointsize = 1.5, labelsize = 12,
#                          main = "Cluster plot",  xlab = NULL, ylab = NULL,
#                          outlier.color = "black", outlier.shape = 19,
#                          outlier.pointsize = pointsize, outlier.labelsize = labelsize,
#                          ggtheme = theme_grey(), ...)
# repel = TRUE
# colnames(ind) <- c("Dim.1", "Dim.2", "clust")
# p <- ggpubr::ggscatter(plot.data, "x", "y",
#                        color="cluster", shape = shape, size = pointsize,
#                        point = "point" %in% geom, 
#                        label = lab,
#                        font.label = labelsize, repel = repel,
#                        mean.point = show.clust.cent, 
#                        ellipse = ellipse, ellipse.type = ellipse.type,
#                        ellipse.alpha = ellipse.alpha, ellipse.level = ellipse.level,
#                        main = main, xlab = xlab, ylab = ylab,
#                        ggtheme = ggtheme, ...