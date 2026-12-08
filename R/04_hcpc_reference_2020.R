

### hcpc DATA_ref2020 & sauvegarde
res.hcpc_DATA_ref2020 = HCPC(res.pca_DATA_ref2020,nb.clust = 7)
saveRDS(res.hcpc_DATA_ref2020,"./Results/DATA_ref2020_resHCPC.RDS")

### TABLES RESULTS HCPC DATA_ref2020
res.hcpc_DATA_ref2020_desc.var <- res.hcpc_DATA_ref2020$desc.var
res.hcpc_DATA_ref2020_desc.var

res.hcpc_DATA_ref2020_cor <- res.hcpc_DATA_ref2020$call$X
res.hcpc_DATA_ref2020_cor <- as.data.frame(res.hcpc_DATA_ref2020_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
res.hcpc_DATA_ref2020_cor$Country_area <- row.names(res.hcpc_DATA_ref2020_cor)
head(res.hcpc_DATA_ref2020_cor)

#### LINKS between COUNTRY_AREA_ano and Clust
head(res.hcpc_DATA_ref2020_cor)
REF_clust_DataRef2020 <- res.hcpc_DATA_ref2020_cor[,c("Country_area","clust")]
head(REF_clust_DataRef2020)
REF_clust_DataRef2020 <- unique(REF_clust_DataRef2020)
REF_clust_DataRef2020 <- as.data.frame(REF_clust_DataRef2020)
head(REF_clust_DataRef2020)
dim(REF_clust_DataRef2020)

INTER <- data.table(res.hcpc_DATA_ref2020_cor)
table(INTER$clust)
res.hcpc_DATA_ref2020_corclust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
                        Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
res.hcpc_DATA_ref2020_corclust <- res.hcpc_DATA_ref2020_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
res.hcpc_DATA_ref2020_corclust <- data.frame(res.hcpc_DATA_ref2020_corclust)
res.hcpc_DATA_ref2020_corclust <- res.hcpc_DATA_ref2020_corclust[order(res.hcpc_DATA_ref2020_corclust$clust),]
dim(res.hcpc_DATA_ref2020_corclust)
table(res.hcpc_DATA_ref2020_corclust$clust)
res.hcpc_DATA_ref2020_corclust$clust <- as.character(res.hcpc_DATA_ref2020_corclust$clust)
table(res.hcpc_DATA_ref2020_corclust$clust)
head(res.hcpc_DATA_ref2020_corclust)
res.hcpc_DATA_ref2020_corclust <- as.data.frame(res.hcpc_DATA_ref2020_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
row.names(res.hcpc_DATA_ref2020_corclust)<-res.hcpc_DATA_ref2020_corclust$clust
res.hcpc_DATA_ref2020_corclust
rm(INTER)
cleanMem()

colnames(res.hcpc_DATA_ref2020_cor)
colnames(res.hcpc_DATA_ref2020_corclust)
head(res.hcpc_DATA_ref2020_cor)
head(res.hcpc_DATA_ref2020_corclust)
res.hcpc_DATA_ref2020_cor <- as.data.frame(res.hcpc_DATA_ref2020_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
colnames(res.hcpc_DATA_ref2020_cor)
colnames(res.hcpc_DATA_ref2020_corclust)
head(res.hcpc_DATA_ref2020_cor)
head(res.hcpc_DATA_ref2020_corclust)

res.hcpc_DATA_ref2020_corf <- rbind(res.hcpc_DATA_ref2020_cor,res.hcpc_DATA_ref2020_corclust)
res.hcpc_DATA_ref2020_corf <- res.hcpc_DATA_ref2020_corf[order(res.hcpc_DATA_ref2020_corf$clust),]
table(res.hcpc_DATA_ref2020_corf$clust)
head(res.hcpc_DATA_ref2020_corf)

# head(res.hcpc_DATA_ref2020_corf)
# res.hcpc_DATA_ref2020_corf$Country_area<-row.names(res.hcpc_DATA_ref2020_corf)
# res.hcpc_DATA_ref2020_corf <- res.hcpc_DATA_ref2020_corf[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
# head(res.hcpc_DATA_ref2020_corf)

### FIGURES RESULTS HCPC DATA_ref2020

png("plot.HCPC_axes12.png", width = 1200, height = 1000, res = 150)
plot(res.hcpc_DATA_ref2020,axes=c(1,2),choice="map",draw.tree=FALSE)
dev.off()
img <- readPNG("plot.HCPC_axes12.png")
grid.newpage()
grid.raster(img)

png("plot.HCPC_axes13.png", width = 1200, height = 1000, res = 150)
plot(res.hcpc_DATA_ref2020,axes=c(1,3),choice="map",draw.tree=FALSE)
dev.off()
img <- readPNG("plot.HCPC_axes13.png")
grid.newpage()
grid.raster(img)

fviz_dend <- fviz_dend(res.hcpc_DATA_ref2020, 
          cex = 0.7,                     # Taille du text
          #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
          palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                      "#25FDE9", "#DF73FF", "#9E9E9E"),
          rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
          rect_border = c("#000000"),           # Couleur du rectangle
          labels_track_height = 500      # Augment l'espace pour le texte
)
fviz_dend

fviz_cluster <- fviz_cluster(res.hcpc_DATA_ref2020,
             repel = TRUE,            # Evite le chevauchement des textes
             show.clust.cent = TRUE, # Montre le centre des clusters
             #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
             palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
                         "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
             ggtheme = theme_minimal(),
             main = "Cluster map"
)
fviz_cluster

ggpubr::show_point_shapes() 
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_corf, "Dim.1", "Dim.2", 
                       color="clust", size = 5, 
                       palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E"), 
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_corf), 
                       font.label = 12, repel = TRUE, 
                       ellipse = FALSE, ellipse.type = "convex", 
                       ellipse.alpha = 0.2, ellipse.level = 0.95, 
                       mean.point=FALSE, 
                       main = "Clusters map init", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)", 
                       ggtheme = theme_minimal() ) 
p <- p + 
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_cor,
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
