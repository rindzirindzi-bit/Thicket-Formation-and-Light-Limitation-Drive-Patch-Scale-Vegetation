## Cluster and indval analyses to detect gradient and thresholds in tree and associated herbaceous composition

setwd("C:/Users/khoza001/Documents/R/R baby/indice species")

library(vegan)



Matrix<-read.csv("MatrixTreeHerb.csv", sep=",", header = TRUE)

Matrix[is.na(Matrix)]<-0
rownames(Matrix)<-Matrix[,1]  
as.factor(Matrix$Trans)



DistBray<- vegdist(Matrix[,2:97], method = "bray") 

Clust <- hclust(DistBray, method = "ward.D")


plot(Clust, hang = -0.01, cex = 0.6) 


Clust3<-cutree(Clust, k=3)
rect.hclust(Clust, k=3, border="cyan")
Clust5<-cutree(Clust, k=5)
rect.hclust(Clust, k=5, border="blue")

## include clusters in the matrix and write to .csv
DataTreeHerbClust<-cbind(Matrix, Clust3, Clust5)
write.csv(DataTreeHerbClust,"Matrix_clusters_GrassHerb.csv", row.names = FALSE)


 



#############################################
# Do indicator taxon analysis (Trees)
# Using matrix from final analysis above and grouping by 8 Ward clusters (see PPT for the annotated dendrogram)

library(indicspecies)

# Set up matrix to include spp data only

MatrixSppT<-MatrixT[,2:27]

ClustersT<-read.csv("Clusters_Tree.csv", header = TRUE)

# create a vector for the indval analysis
Clusters_vectorT <- as.factor(ClustersT$Cluster_tree)
# The grouping variable must be in the form of a vector, i.e. the columns of cluster values

indvalT = multipatt(MatrixSppT, Clusters_vectorT, control = how(nperm = 1000))
summary(indvalT, indvalcomp = TRUE)

# Extract the 'sign' (significance) component containing indicator values and p-values
indicator_values_T <- indvalT$sign

# Save the indicator values to a CSV file
write.csv(indicator_values_T, "treetreeindicator_values_T.csv", row.names = TRUE)

# Load required packages for herbaceous species grouping based on the tree cluster groups
library(indicspecies)  
library(dplyr)         


MatrixH <- read.csv("MatrixHerb.csv", header = TRUE)


MatrixSppH <- MatrixH[, 2:72]

indvalH <- multipatt(MatrixSppH, Clusters_vectorT, control = how(nperm = 1000))


indval_summary <- summary(indvalH, indvalcomp = TRUE)

print(indval_summary)

# Write the full summary of indicator values and p-values to a CSV
write.csv(indval_summary$indvalcomp, "indval_summary_herb.csv", row.names = TRUE)


#Figure 4a and bDendogram 

library(vegan)        
library(factoextra)  
library(dplyr)        


MatrixT <- read.csv("MatrixTree.csv", sep = ",", header = TRUE)
Env <- read.csv("Env.csv", sep = ",", header = TRUE)


MatrixT[is.na(MatrixT)] <- 0
rownames(MatrixT) <- MatrixT[, 1]  
DistBrayT <- vegdist(MatrixT[, 2:27], method = "bray") # Species data
ClustT <- hclust(DistBrayT, method = "ward.D")
ClustT5 <- cutree(ClustT, k = 5)
Env$ClustT5 <- ClustT5

# Define manual colors for clusters
manual_colors <- c("darkseagreen1", "#228B22","#41ab5d", "#006400","#90EE90" )

# Plot dendrogram with custom branch colors
fviz_dend(ClustT,
          k = 5,
          horiz = T,
          k_colors = manual_colors,           
          show_labels = F,                 
          color_labels_by_k = F,           
          cex = 0.6,                          
          lwd = 1,                         
          rect = TRUE,
          rect_fill = T,
          rect_lwd = 0.3) +                  
  theme_minimal() +                          
  theme(panel.grid = element_blank(),         
        axis.text = element_blank(),         
        axis.ticks = element_blank(),         
        panel.border = element_blank())    








#Boxplot figure 4a)
Envdata<-read.csv("Env.csv", header = TRUE)

library(ggplot2)
library(gridExtra)  # For arranging multiple plots


# Load necessary libraries
library(ggplot2)
library(ggpubr)

install.packages("dunn.test")
library(dunn.test)  

# Perform Kruskal-Wallis test
kruskal_tree <- kruskal.test(Tree.cover.... ~ Cluster_tree, data = Envdata)
kruskal_transmittance <- kruskal.test(Transmittance ~ Cluster_tree, data = Envdata)
kruskal_lai <- kruskal.test(LAI ~ Cluster_tree, data = Envdata)

# Post-hoc pairwise comparisons
posthoc_tree <- dunn.test(Envdata$Tree.cover...., Envdata$Cluster_tree, method = "bonferroni")
posthoc_transmittance <- dunn.test(Envdata$Transmittance, Envdata$Cluster_tree, method = "bonferroni")
posthoc_lai <- dunn.test(Envdata$LAI, Envdata$Cluster_tree, method = "bonferroni")



# Manually assign significance letters based on pairwise results
letters_tree <- c("a", "a", "b", "b", "c")  # Example for Tree Cover, replace with actual significance result
letters_transmittance <- c("a", "a", "a", "a", "b")  # Example for Transmittance
letters_lai <- c("a", "a", "a", "a", "b")  # Example for LAI

# Prepare a data frame of significance letters and corresponding Cluster_tree levels
letters_df_tree <- data.frame(Cluster_tree = c("A", "B", "C", "D", "E"), letters = letters_tree)
letters_df_transmittance <- data.frame(Cluster_tree = c("A", "B", "C", "D", "E"), letters = letters_transmittance)
letters_df_lai <- data.frame(Cluster_tree = c("A", "B", "C", "D", "E"), letters = letters_lai)

# Boxplot for Tree Cover with significance letters
plot1 <- ggplot(Envdata, aes(x = Cluster_tree, y = Tree.cover...., fill = Cluster_tree)) + 
  geom_boxplot(fill = "darkgrey", color = "black", outlier.size = 2, outlier.colour = "black", width = 0.5) +
  stat_boxplot(geom = "errorbar", width = 0.2, color = "black") +
  theme_bw() +
  labs(x = "Tree Cluster", y = "Tree Cover (%)") +
  theme(panel.grid = element_blank(),         
        axis.text.x = element_text(hjust = 1),  
        axis.ticks = element_line()) +
  geom_text(data = letters_df_tree, aes(x = Cluster_tree, label = letters, 
                                        y = max(Envdata$Tree.cover....) + 5),  
            position = position_dodge(0.9))

# Boxplot for Transmittance with significance letters
plot2 <- ggplot(Envdata, aes(x = Cluster_tree, y = Transmittance, fill = Cluster_tree)) + 
  geom_boxplot(fill = "darkgrey",color = "black", outlier.size = 2, outlier.colour = "black", width = 0.5) +
  stat_boxplot(geom = "errorbar", width = 0.2, color = "black") +
  theme_bw() +
  labs(x = "Tree Cluster", y = "Light Transmittance (%)") +
  theme(panel.grid = element_blank(),         
        axis.text.x = element_text(hjust = 1),  
        axis.ticks = element_line()) +
  geom_text(data = letters_df_transmittance, aes(x = Cluster_tree, label = letters, 
                                                 y = max(Envdata$Transmittance) + 5),  
            position = position_dodge(0.9))

# Boxplot for LAI with significance letters
plot3 <- ggplot(Envdata, aes(x = Cluster_tree, y = LAI, fill = Cluster_tree)) + 
  geom_boxplot(fill = "darkgrey",color = "black", outlier.size = 2, outlier.colour = "black", width = 0.5) +
  stat_boxplot(geom = "errorbar", width = 0.2, color = "black") +
  theme_bw() +
  labs(x = "Tree Cluster", y = "LAI") +
  theme(panel.grid = element_blank(),         
        axis.text.x = element_text(hjust = 1),  
        axis.ticks = element_line()) +
  geom_text(data = letters_df_lai, aes(x = Cluster_tree, label = letters, 
                                       y = max(Envdata$LAI) + 0.1),  
            position = position_dodge(0.9))


# Arrange all three plots in one row using gridExtra
library(gridExtra)
grid.arrange(plot1, plot2, plot3, ncol = 3)
grid.arrange(plot1, plot2, plot3, ncol = 1)

