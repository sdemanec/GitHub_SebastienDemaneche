
head(TABLE_ACP3)
dim(TABLE_ACP3)
colnames(TABLE_ACP3)
res.pca_TABLE3 = PCA(TABLE_ACP3,scale.unit=F,ncp=5,graph=T,
                     quali.sup=c(1))

fviz_pca_var(res.pca_TABLE3,
             title = "Variables factor map (PCA)")

Table3_ACP <- data.frame(res.pca_TABLE3$var$cor)
head(Table3_ACP)
Table3_ACP[order(-Table3_ACP$Dim.1),]
Table3_ACP[order(-Table3_ACP$Dim.2),]
Table3_ACP[order(-Table3_ACP$Dim.3),]
res.pca_TABLE3$eig

### figures PCA reference 2020
plot.PCA(res.pca_TABLE3, axes=c(1,2), choix="var",lim.cos2.var = 0.02)
plot.PCA(res.pca_TABLE3, axes=c(1,3), choix="var",lim.cos2.var = 0)
plot.PCA(res.pca_TABLE3, axes=c(1,2), choix="ind",lim.cos2.var = 0)
