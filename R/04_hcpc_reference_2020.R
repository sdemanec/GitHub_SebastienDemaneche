
res.hcpc_TABLE3 = HCPC(res.pca_TABLE3,nb.clust = 7)
res.hcpc_TABLE3$desc.var

COORD <- res.hcpc_TABLE3$call$X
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

table(COORD_clust$clust)
colnames(COORD)
colnames(COORD_clust)
head(COORD)
inter <- paste(row.names(COORD),"_","r2020",sep="")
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

### Figures hcpc reference 2020

plot(res.hcpc_TABLE3,axes=c(1,2),choice="map",draw.tree=FALSE)
plot(res.hcpc_TABLE3,axes=c(1,3),choice="map",draw.tree=FALSE)

fviz_dend(res.hcpc_TABLE3, 
          cex = 0.7,                     # Taille du text
          #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
          palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                      "#25FDE9", "#DF73FF", "#9E9E9E"),
          rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
          rect_border = c("#000000"),           # Couleur du rectangle
          labels_track_height = 500      # Augment l'espace pour le texte
)


fviz_cluster(res.hcpc_TABLE3,
             repel = TRUE,            # Evite le chevauchement des textes
             show.clust.cent = TRUE, # Montre le centre des clusters
             #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
             palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                         "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
             ggtheme = theme_minimal(),
             main = "Cluster map"
)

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
