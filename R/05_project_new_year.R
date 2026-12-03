
res.predict <- predict(res.pca_TABLE3, newdata = TABLE2_ACP3)
res.predict

head(res.predict$coord)
dim(res.predict$coord)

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

COORD_indsup <- data.frame(res.predict$coord)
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
COORD_indsup[COORD_indsup$clust == "7",]$clust <- "7new"
COORD_indsup[COORD_indsup$clust == "7-3",]$clust <- "7-3new"
COORD_indsup <- COORD_indsup[COORD_indsup$clust != "X",]
head(COORD_indsup)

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

#### figures 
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



