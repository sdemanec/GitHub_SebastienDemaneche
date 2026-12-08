

#### Missing value imputation
head(New_DATA_PCA)
head(New_DATA_PCA[is.na(New_DATA_PCA$CL1_1.9),]) 
Mean_ref <- colMeans(New_DATA_PCA,na.rm=TRUE)

for (var in
c("CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
"CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
"CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
              "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")) {
  New_DATA_PCA[[var]][is.na(New_DATA_PCA[[var]])] <- Mean_ref[var]
}
head(New_DATA_PCA)
head(New_DATA_PCA[is.na(New_DATA_PCA$CL1_1.9),])
####################################################################################

#### PREDICTION New DATA projection - REFERENCE 2020 DATA
res.predict_New_DATA <- predict(res.pca_DATA_ref2020, newdata = New_DATA_PCA)
res.predict_New_DATA
saveRDS(res.predict_New_DATA,"./Results/New_DATA_respredict.RDS")

### Coordinates New Data
head(res.predict_New_DATA$coord)
dim(res.predict_New_DATA$coord)
res.predict_New_DATA_cor <- data.frame(res.predict_New_DATA$coord)
head(res.predict_New_DATA_cor)
res.predict_New_DATA_cor$Country_area <- row.names(res.predict_New_DATA_cor)
head(res.predict_New_DATA_cor)

#### LINK Country_area New Data into Clust of Data reference 2020 -same link between Country area <-> Clust
table(res.predict_New_DATA_cor$Country_area)
table(REF_clust_DataRef2020$Country_area)

# Specific Data 2025 to have more link into a Cluster
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS",]$Country_area <- "C10_MBS_S1"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO",]$Country_area <- "C5_NAO_S1"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS",]$Country_area <- "C8_MBS_S1"
table(res.predict_New_DATA_cor$Country_area)
table(REF_clust_DataRef2020$Country_area)
##############################################

res.predict_New_DATA_cor <- merge(res.predict_New_DATA_cor,REF_clust_DataRef2020,by=c("Country_area"),all.x=TRUE)
head(res.predict_New_DATA_cor)

# Specific Data 2025 to have more link into a Cluster
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS_S1",]$Country_area <- "C10_MBS"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO_S1",]$Country_area <- "C5_NAO"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS_S1",]$Country_area <- "C8_MBS"
table(res.predict_New_DATA_cor$Country_area)
table(REF_clust_DataRef2020$Country_area)
##############################################

res.predict_New_DATA_cor$clust <- as.character(res.predict_New_DATA_cor$clust)
res.predict_New_DATA_cor[is.na(res.predict_New_DATA_cor$clust),]$clust <- "X"
res.predict_New_DATA_cor$clust <- paste(as.character(res.predict_New_DATA_cor$clust),"new",sep="")
table(res.predict_New_DATA_cor$clust)
# COORD_indsup[COORD_indsup$clust == "1",]$clust <- "1new"
# COORD_indsup[COORD_indsup$clust == "2",]$clust <- "2new"
# COORD_indsup[COORD_indsup$clust == "3",]$clust <- "3new"
# COORD_indsup[COORD_indsup$clust == "4",]$clust <- "4new"
# COORD_indsup[COORD_indsup$clust == "5",]$clust <- "5new"
# COORD_indsup[COORD_indsup$clust == "7",]$clust <- "7new"
# COORD_indsup[COORD_indsup$clust == "7-3",]$clust <- "7-3new"
# COORD_indsup <- COORD_indsup[COORD_indsup$clust != "X",]
head(res.predict_New_DATA_cor)
table(res.predict_New_DATA_cor$clust)
row.names(res.predict_New_DATA_cor) <- paste(res.predict_New_DATA_cor$Country_area,"new",sep="")
res.predict_New_DATA_cor <- res.predict_New_DATA_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
head(res.predict_New_DATA_cor)
table(res.predict_New_DATA_cor$clust)

INTER <- data.table(res.predict_New_DATA_cor)
table(INTER$clust)
res.predict_New_DATA_corclust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                           Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
res.predict_New_DATA_corclust <- res.predict_New_DATA_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
res.predict_New_DATA_corclust <- data.frame(res.predict_New_DATA_corclust)
res.predict_New_DATA_corclust <- res.predict_New_DATA_corclust[order(res.predict_New_DATA_corclust$clust),]
dim(res.predict_New_DATA_corclust)
row.names(res.predict_New_DATA_corclust) <- res.predict_New_DATA_corclust$clust
res.predict_New_DATA_corclust
table(res.predict_New_DATA_corclust$clust)
head(res.predict_New_DATA_corclust)
dim(res.predict_New_DATA_corclust)

colnames(res.predict_New_DATA_cor)
colnames(res.predict_New_DATA_corclust)
res.predict_New_DATA_corf <- rbind(res.predict_New_DATA_cor,res.predict_New_DATA_corclust)
res.predict_New_DATA_corf <- res.predict_New_DATA_corf[order(res.predict_New_DATA_corf$clust),]
table(res.predict_New_DATA_corf$clust)
head(res.predict_New_DATA_corf)

colnames(res.predict_New_DATA_corf)
colnames(res.hcpc_DATA_ref2020_corf)
head(res.predict_New_DATA_corf)
head(res.hcpc_DATA_ref2020_corf)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- rbind(res.hcpc_DATA_ref2020_corf,res.predict_New_DATA_corf)
head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust),]
head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$Country_area <- row.names(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
    !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$Country_area %in% 
      c("1","2","3","4","5","6","7","1new","2new","3new","4new","5new","6new","7new","Xnew")),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]

table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)


#### figures 
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust <- as.character(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust <- as.character(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- 
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
    !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("Xnew")),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
    !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("Xnew")),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <-
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
    order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <-
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
    order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust),]
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)


ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#000000","#404040","#FF0000","#B22222","#00FF00","#228B22",
                                   "#0000FF","#1F3A93","#25FDE9","#168A8A","#DF73FF", "#9E9E9E","#666666"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters map init & new", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend = FALSE
  ) + 
  scale_shape_manual(values = c(1,1,2,2,3,3,4,4,5,5,6,7,7,8,8)) +
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("1","1new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("1","1new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#000000","#404040"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters1 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("2","2new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("2","2new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#FF0000","#B22222"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters2 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("3","3new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("3","3new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#00FF00","#228B22"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters3 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("4","4new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("4","4new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#0000FF","#1F3A93"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters4 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("5","5new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("5","5new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#25FDE9","#168A8A"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters5 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("6","6new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("6","6new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#DF73FF","#DF73FF"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters6 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6,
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

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("7","7new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("7","7new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#9E9E9E","#666666"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters7 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7,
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
