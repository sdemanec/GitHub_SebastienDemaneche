

### PCA DATA_ref2020 & sauvegarde
head(DATA_ref2020_PCA)
dim(DATA_ref2020_PCA)
colnames(DATA_ref2020_PCA)
res.pca_DATA_ref2020 = PCA(DATA_ref2020_PCA,scale.unit=F,ncp=5,graph=T,
                     quali.sup=c(1))
saveRDS(res.pca_DATA_ref2020,"./Results/DATA_ref2020_resPCA.RDS")

### FIGURES RESULTS PCA DATA_ref2020
fviz_pca_var <- fviz_pca_var(res.pca_DATA_ref2020,
             title = "Variables factor map (PCA)")
fviz_pca_var
plot.PCA_axes12 <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,2), choix="var",lim.cos2.var = 0.02)
plot.PCA_axes12
plot.PCA_axes13 <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,3), choix="var",lim.cos2.var = 0)
plot.PCA_axes13
plot.PCA_ind <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,2), choix="ind",lim.cos2.var = 0)
plot.PCA_ind

### TABLES RESULTS PCA DATA_ref2020
res.pca_DATA_ref2020cor <- data.frame(res.pca_DATA_ref2020$var$cor)
head(res.pca_DATA_ref2020cor)
res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.1),]
res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.2),]
res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.3),]
res.pca_DATA_ref2020eig <- data.frame(res.pca_DATA_ref2020$eig)
res.pca_DATA_ref2020eig
