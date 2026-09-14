# STATISTICS FOR HIGH DIMENSIONAL DATA #


#-----------------------
# DESCRIPTIVE ANALYSIS
#-----------------------


# Setting up data
library(readxl)
library(cluster)
library(corrplot)

rm(list=ls())
setwd("/Users/mariagnoli/Desktop/uni/LMEC/Anno 1/Semestre 2/Bimestre 3/Statistics/Exam data sets 24-25/WDI")

data <- data.frame(read_xlsx("WDI1993EXCEL.xlsx"))

rownames(data) <- data$Country

data$Country <- NULL

head(rownames(data))

str(data)

dim(data)

summary(data)

sapply(data, sd)

data_summary <- data.frame(
  Mean = sapply(data, mean),
  SD = sapply(data, sd),
  Min = sapply(data, min),
  Max = sapply(data, max)
)
print(data_summary)

colnames(data)
any(is.na(data)) #no missing values
duplicated_rows = data[duplicated(data), ] #no duplicated rows

data.c <- data[33:132,] #just countries, not groups
data.g <- data[1:32,] #just groups, not single countries

# Raw distributions
hist(data.c$Carbon, main = "Carbon distribution", xlab = "Carbon",  breaks=40, col = "lightblue")
hist(data.c$Carbon, main = "Carbon distribution", xlab = "Carbon",  breaks=40, col = "lightblue", freq = FALSE) #esempio di density

hist(data.c$Consume, main = "Consume distribution", xlab = "Consume", breaks=40, col = "lightblue")
hist(data.c$Education, main = "Education distribution", xlab = "Education", breaks=40, col = "lightblue")
hist(data.c$Energy, main = "Energy distribution", xlab = "Energy", breaks=40, col = "lightblue")
hist(data.c$Gross, main = "Gross distribution", xlab = "Gross", breaks=40, col = "lightblue")
hist(data.c$Mineral, main = "Mineral distribution", xlab = "Mineral", breaks=40, col = "lightblue")
hist(data.c$Forest, main = "Forest distribution", xlab = "Forest", breaks=40, col = "lightblue")
hist(data.c$Particulate, main = "Particulate distribution", xlab = "Particulate", breaks=40, col = "lightblue")

# Dataset with only standardization (no log)
data.c_sc <- scale(data.c)
data.c_sc <- as.data.frame(data.c_sc)

data.c_sc$sc_Carbon <- data.c_sc$Carbon
data.c_sc$sc_Education <- data.c_sc$Education
data.c_sc$sc_Energy <- data.c_sc$Energy
data.c_sc$sc_Mineral <- data.c_sc$Mineral
data.c_sc$sc_Forest <- data.c_sc$Forest
data.c_sc$sc_Particulate <- data.c_sc$Particulate
data.c_sc$sc_Consume <- data.c_sc$Consume
data.c_sc$sc_Gross <- data.c_sc$Gross
data.c_sc = subset(data.c_sc, select = -c(Carbon,Education,Energy,Mineral,Forest,Particulate,Gross,Consume)) #remove raw variables


#Dataset with only log (no standardization, just for skewed variables, hence excluding consumption and gross)
data.c_log <- data.c

data.c_log$log_Carbon <- log(data.c$Carbon+1)
data.c_log$log_Education <- log(data.c$Education+1)
data.c_log$log_Energy <- log(data.c$Energy+1)
data.c_log$log_Mineral <- log(data.c$Mineral+1)
data.c_log$log_Forest <- log(data.c$Forest+1)
data.c_log$log_Particulate <- log(data.c$Particulate+1)
data.c_log = subset(data.c_log, select = -c(Carbon,Education,Energy,Mineral,Forest,Particulate)) #remove raw variables

#Log transformation + standardization:
data.c_lsc <- scale(data.c_log)
data.c_lsc <- as.data.frame(data.c_lsc)

data.c_lsc$lsc_Carbon <- data.c_lsc$log_Carbon
data.c_lsc$lsc_Education <- data.c_lsc$log_Education
data.c_lsc$lsc_Energy <- data.c_lsc$log_Energy
data.c_lsc$lsc_Mineral <- data.c_lsc$log_Mineral
data.c_lsc$lsc_Forest <- data.c_lsc$log_Forest
data.c_lsc$lsc_Particulate <- data.c_lsc$log_Particulate
data.c_lsc$sc_Consume <- data.c_lsc$Consume
data.c_lsc$sc_Gross <- data.c_lsc$Gross
data.c_lsc = subset(data.c_lsc, select = -c(Gross,Consume,
                                            log_Carbon,log_Education,log_Energy,log_Mineral,log_Forest,log_Particulate)) #remove raw variables

#Final distributions of log-standardized variables:
hist(data.c_lsc$lsc_Carbon, main = "lsc_Carbon distribution", xlab = "lsc_Carbon", breaks=40, col = "lightblue")
hist(data.c_lsc$lsc_Education, main = "lsc_Education distribution", xlab = "lsc_Education", breaks=40, col = "lightblue")
hist(data.c_lsc$lsc_Energy, main = "lsc_Energy distribution", xlab = "lsc_Energy", breaks=40, col = "lightblue")
hist(data.c_lsc$lsc_Mineral, main = "lsc_Mineral distribution", xlab = "lsc_Mineral", breaks=40, col = "lightblue")
hist(data.c_lsc$lsc_Forest, main = "lsc_Forest distribution", xlab = "lsc_Forest", breaks=40, col = "lightblue")
hist(data.c_lsc$lsc_Particulate, main = "lsc_Particulate distribution", xlab = "lsc_Particulate", breaks=40, col = "lightblue")
hist(data.c_lsc$sc_Consume, main = "sc_Consume distribution", xlab = "sc_Consume", breaks=40, col = "lightblue")
hist(data.c_lsc$sc_Gross, main = "sc_Gross distribution", xlab = "sc_Gross", breaks=40, col = "lightblue")

#Correlation matrix
cor_matrix_lsc <- cor(data.c_lsc, use = "complete.obs") #Ha senso tenerci dentro la dummy??
print(cor_matrix_lsc)

corrplot(cor_matrix_lsc,
         method = "color",
         type = "upper",
         col = colorRampPalette(c("#B2182B", "#FEE0B6", "#FFFFFF", "#BFD3E6", "#2166AC"))(200),
         addCoef.col = "black",         # numeri
         number.cex = 0.7,              # dimensione numeri
         tl.cex = 0.9,                  # dimensione etichette
         tl.col = "black",              # colore etichette
         tl.srt = 45,                   # rotazione etichette
         mar = c(0, 0, 1, 0),           # margini
         cl.cex = 0.7                   # dimensione legenda
)


#-----------------------------------------------------------------------------
#JUST FOR THE APPENDIX TO JUSTIFY NOT HAVING LOG-TRASFORMED Gross AND Consume 
#-----------------------------------------------------------------------------

#test normality of scaled Gross and Consume
shapiro.test(data.c_lsc$sc_Gross) #p<0.05, so not normal
shapiro.test(data.c_lsc$sc_Consume) #p<0.05, so not normal

#try to log-scale Gross and Consume and see whwther normality is reached
data.c_lsc$lsc_Consume <- scale(log(data.c$Consume +1))
data.c_lsc$lsc_Gross <- scale(log(data.c$Gross +1))

data.c_lsc[is.na(data.c_lsc)] <- 0 #there is a NaN to be transformed in zero in lsc_Gross

#check normality of log-scaled Gross and Consume
shapiro.test(data.c_lsc$lsc_Gross) #p<0.05, so not normal anyway
shapiro.test(data.c_lsc$lsc_Consume) #p<0.05, so not normal anyway

#we can try to plot the distributions and see if something has improved or not
par(mfrow=c(2,2))
hist(data.c_lsc$sc_Gross, main = "sc_Gross distribution", xlab = "sc_Gross", breaks=40, col = "lightblue")
qqnorm(data.c_lsc$sc_Gross); qqline(data.c_lsc$sc_Gross, col = "red")
hist (data.c_lsc$lsc_Gross, main = "lsc_Gross distribution", xlab = "lsc_Gross", breaks=40, col = "lightblue")
qqnorm(data.c_lsc$lsc_Gross); qqline(data.c_lsc$lsc_Gross, col = "red")


par(mfrow=c(2,2))
hist(data.c_lsc$sc_Consume, main = "sc_Consume distribution", xlab = "sc_Consume", breaks=40, col = "lightblue")
qqnorm(data.c_lsc$sc_Consume); qqline(data.c_lsc$sc_Consume, col = "red")
hist (data.c_lsc$lsc_Consume, main = "lsc_Consume distribution", xlab = "lsc_Consume", breaks=40, col = "lightblue")
qqnorm(data.c_lsc$lsc_Consume); qqline(data.c_lsc$lsc_Consume, col = "red")

#the situation has even worsened, so we will not use the log-scaled variables lsc_Consume and lsc_Gross in the PCA analysis. Now we drop it
data.c_lsc <- subset(data.c_lsc, select = -c(lsc_Consume, lsc_Gross) )


#-----------------------------------------------------------------------------------------
# PRINCIPAL   COMPONENTS   ANALYSIS  (NO EDUCATION)
#-----------------------------------------------------------------------------------------
data.c_lsc_noeduc <- data.c_lsc[, !colnames(data.c_lsc) %in% "lsc_Education"]
output_pca_noeduc <- prcomp(data.c_lsc_noeduc, center = TRUE)
summary(output_pca_noeduc)

# Visualization of PCA results
lambda <- round(output_pca_noeduc$sdev^2, 3) #explained variance
lambda
cumvar_noeduc <- round(cumsum(output_pca_noeduc$sdev^2 / sum(output_pca_noeduc$sdev^2)), 3) #varianza cumulata
cumvar_noeduc

#screeplot + loadings
par(mfrow = c(1,1))
screeplot(output_pca_noeduc, type = "lines", main = "Scree Plot - PCA without lsc_Education")

D<-matrix(0,7,7)
diag(D)<-lambda
C <- as.matrix(output_pca_noeduc$rotation) 
loadings <- C %*% sqrt(D) # Component loadings 
round(loadings, 3)  

# Store component score coefficients and w scores
Dinv <- diag(1/lambda)
stand.coeff <- C %*% Dinv
scores_lsc_noeduc <- as.matrix(data.c_lsc_noeduc) %*% stand.coeff

# standardized scores
U <- sweep(output_pca_noeduc$x, 2, output_pca_noeduc$sdev, FUN = "/")
colnames(U) <- paste0("PC", 1:ncol(U), "_std")

round(apply(U[,1:3], 2, mean), 3)
round(apply(U[,1:3], 2, sd), 3)

#------ GRAPHIC RESENTATION PCA -------#

# PCA with rotation (to facilitare the interpretation)
output_pca_mod <- output_pca_noeduc
output_pca_mod$rotation <- output_pca_noeduc$rotation *(1)
Z <- scale(data.c_lsc_noeduc, center = TRUE, scale = TRUE)
output_pca_mod$x <- Z %*% output_pca_mod$rotation

# Standardized scores with rotation
U <- sweep(output_pca_mod$x, 2, output_pca_mod$sdev, FUN = "/")
colnames(U) <- paste0("PC", 1:ncol(U), "_std")

# Matrix of components (correlation between variables and PC)
H <- t(cor(Z, output_pca_mod$x)[,1:3])
colnames(H) <- colnames(data.c_lsc_noeduc)

# BIPLOT PC1-PC2 
plot(U[,1:2], main = "Standardized Scores - PC1 vs PC2 (WDI)", type = "n", xlab = "PC1", ylab = "PC2")
text(U[,1:2], rownames(Z), cex = 0.7)
abline(h = 0, v = 0, col = "gray", lty = 3)
ucircle <- cbind(cos((0:360)/180*pi), sin((0:360)/180*pi))
polygon(ucircle, lty = "dashed", border = "gray", lwd = 1)

# BIPLOT PC1-PC3 
plot(U[,c(1,3)], main = "Standardized Scores - PC1 vs PC3 (WDI)", type = "n", xlab = "PC1", ylab = "PC3")
text(U[,c(1,3)], rownames(Z), cex = 0.7)
abline(h = 0, v = 0, col = "gray", lty = 3)
polygon(ucircle, lty = "dashed", border = "gray", lwd = 1)

# BIPLOT PC2-PC3 (unità)
plot(U[,2:3], main = "Standardized Scores - PC2 vs PC3 (WDI)", type = "n", xlab = "PC2", ylab = "PC3")
text(U[,2:3], rownames(Z), cex = 0.7)
abline(h = 0, v = 0, col = "gray", lty = 3)
polygon(ucircle, lty = "dashed", border = "gray", lwd = 1)

# Graph of variables in the PC1-PC2 plane
plot(t(H[1:2,]), main = "Variables in PC1-PC2 Plane", type = "n", xlim = c(-1,1), ylim = c(-1,1),
     xlab = "PC1", ylab = "PC2")
text(t(H[1:2,]), colnames(Z), cex = 0.8)
arrows(0, 0, t(H)[,1], t(H)[,2], length = 0.1, col = "black")
abline(h = 0, v = 0, col = "gray", lty = 3)

# Graph of variables in the PC1-PC3 plane
plot(t(H[c(1,3),]), main = "Variables in PC1-PC3 Plane", type = "n", xlim = c(-1,1), ylim = c(-1,1),
     xlab = "PC1", ylab = "PC3")
text(t(H[c(1,3),]), colnames(Z), cex = 0.8)
arrows(0, 0, t(H)[,1], t(H)[,3], length = 0.1, col = "black")
abline(h = 0, v = 0, col = "gray", lty = 3)

# Graph of variables in the PC2-PC3 plane
plot(t(H[2:3,]), main = "Variables in PC2-PC3 Plane", type = "n", xlim = c(-1,1), ylim = c(-1,1),
     xlab = "PC2", ylab = "PC3")
text(t(H[2:3,]), colnames(Z), cex = 0.8)
arrows(0, 0, t(H)[,2], t(H)[,3], length = 0.1, col = "black")
abline(h = 0, v = 0, col = "gray", lty = 3)

# Biplot - PC1 vs PC2 (units + variables)
biplot(x = U[,1:2], y = t(H[1:2,]), cex = c(.7, .7), col = c("black", "red"),
       expand = 0.5, xlab = "PC1", ylab = "PC2",
       xlim = c(-3, 3), ylim = c(-3, 3))
polygon(ucircle, lty = "dashed", border = "red", lwd = 1)

# Biplot - PC1 vs PC3 (units + variables)
biplot(x = U[,c(1,3)], y = t(H[c(1,3),]), cex = c(.7, .7), col = c("black", "red"),
       expand = 0.5, xlab = "PC1", ylab = "PC3",
       xlim = c(-3, 3), ylim = c(-3, 3))
polygon(ucircle, lty = "dashed", border = "red", lwd = 1)

# Biplot - PC2 vs PC3 (units + variables)
biplot(x = U[,2:3], y = t(H[2:3,]), cex = c(.7, .7), col = c("black", "red"),
       expand = 0.5, xlab = "PC2", ylab = "PC3",
       xlim = c(-3, 3), ylim = c(-3, 3))
polygon(ucircle, lty = "dashed", border = "red", lwd = 1)

# Explained variance by each variable in the planes
apply(H[1:2,]^2, 2, sum)  # PC1 + PC2
apply(H[1:3,]^2, 2, sum)  # PC1 + PC2 + PC3




# -------------------------------------------------------------------------------------
# C L U S T E R   A N A L Y S I S   (NO EDUCATION)
# -------------------------------------------------------------------------------------

library(cluster)

# -------------------------
# GERARCHIC WITH DISTANCES
# -------------------------

# Manhattan distance between observations in the dataset (without Education)
distance <- dist(data.c_lsc_noeduc, method = 'manhattan')
print(distance, digits = 3)

# Centroid method
hc.ce <- hclust(distance, method = 'complete')
plot(hc.ce)

member.ce.3 <- cutree(hc.ce, k = 3)
table(member.ce.3)  

# Ward Method
hc.w <- hclust(distance, method = 'ward.D')
plot(hc.w)

# Compute approximate cut heights
height_3 <- hc.w$height[length(hc.w$height) - 2]  # for 3 clusters
height_4 <- hc.w$height[length(hc.w$height) - 3]  # for 4 clusters

# Draw adjusted horizontal lines
abline(h = height_3 + 0.03 * diff(range(hc.w$height)), col = "red", lty = 2)  # slightly higher
abline(h = height_4 + 0.05 * diff(range(hc.w$height)), col = "blue", lty = 2)  

member <- data.frame(cutree(hc.w, k = c(3, 4, 5, 6, 7, 8, 9)))
member

# Save two results for comparison
member.w.3 <- cutree(hc.w, k = 3)
member.w.4 <- cutree(hc.w, k = 4)

table(member.w.3)
table(member.w.4)  

# SILHOUETTE ANALYSIS

sil <- rep(NA, 9)
for (k in 2:10) {
  km.res <- kmeans(data.c_lsc_noeduc, centers = k, nstart = 50)
  sil[k - 1] <- mean(silhouette(km.res$cluster, dist(data.c_lsc_noeduc))[, 3])
}

plot(2:10, sil, type = "b", pch = 19,
     xlab = "k", ylab = "Average silhouette width")

# -------------------------
# K-MEANS CLUSTERING
# -------------------------

set.seed(1234)

# K-means with k = 3, 4, 5
kc.3 <- kmeans(data.c_lsc_noeduc, 3, nstart = 50)
kc.4 <- kmeans(data.c_lsc_noeduc, 4, nstart = 50)

table(kc.3$cluster)
table(kc.4$cluster)

# WSS = within-cluster sum of squares 
wss <- sapply(1:10, function(k) {
  kmeans(data.c_lsc_noeduc, centers = k, nstart = 50)$tot.withinss
})

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters", ylab = "Within-cluster sum of squares")

# Compute BSS/TSS

tss <- sum(scale(data.c_lsc_noeduc, center = TRUE, scale = FALSE)^2)
bss_tss <- 1 - wss / tss

plot(1:10, bss_tss, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of clusters", ylab = "Explained Variance (BSS/TSS)")

# ------------ CLUSTERS COMPARISON (KMEANS E WARD) --------------#

# First, order graphs from the largest to the smallest
cluster_sizes.kc.4 <- table(kc.4$cluster)
ordered_clusters.kc.4 <- order(cluster_sizes.kc.4, decreasing = TRUE)
new_cluster_labels.kc.4 <- match(kc.4$cluster, ordered_clusters.kc.4)
kc.4$cluster <- new_cluster_labels.kc.4
member.kc.4 <- data.frame(
  row.names = rownames(data.c_lsc_noeduc),
  Cluster.kc.4 = kc.4$cluster
)


cluster_sizes.w.4 <- table(member.w.4)
ordered_clusters.w.4 <- order(cluster_sizes.w.4, decreasing = TRUE)
new_cluster_labels.w.4 <- match(member.w.4, ordered_clusters.w.4)
member.w.4 <- new_cluster_labels.w.4
member.w.4 <- data.frame(
  row.names = rownames(data.c_lsc_noeduc),
  Cluster.w.4 = member.w.4
)

# COUNTRIES IN EACH CLUSTER
table (member.w.4)
table (member.kc.4$Cluster.kc.4)
table(as.matrix(member.w.4), as.matrix(member.kc.4$Cluster.kc.4))

# VARIABLES MEANS IN DIFFERENT METHODS 
aggregate(data.c_lsc_noeduc, list(member.w.4$Cluster.w.4), mean)
aggregate(data.c_lsc_noeduc, list(member.kc.4$Cluster.kc.4), mean)

pcs <- output_pca_noeduc$x  # This is a matrix with the principal components
pc_means.kc.4 <- aggregate(pcs, list(Cluster = member.kc.4$Cluster.kc.4), mean)
pc_means.w.4 <- aggregate(pcs, list(Cluster = member.w.4$Cluster.w.4), mean)

# With 4 clusters (k-means), the groups obtained are:
cluster_membership <- data.frame(
  Country = rownames(data.c_lsc_noeduc),
  Cluster = kc.4$cluster
)
cluster_membership <- cluster_membership[order(cluster_membership$Cluster), ]
View(cluster_membership)

# ------------- CLUSTER VISUALIZATION (KMEANS E WARD) -----------------------------#

pca_df <- data.frame(
  PC1 = output_pca_noeduc$x[, 1],
  PC2 = output_pca_noeduc$x[, 2],
  PC3 = output_pca_noeduc$x[, 3],
  Cluster = as.factor(kc.4$cluster)
)

library(ggplot2)

ggplot(pca_df, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(size = 3) +
  labs(
    x = "Principal Component 1",
    y = "Principal Component 2") +
  theme_minimal() +
  scale_color_discrete(name = "Cluster") +
  theme(legend.position = "top")

ggplot(pca_df, aes(x = PC1, y = PC3, color = Cluster)) +
  geom_point(size = 3) +
  labs(
    x = "Principal Component 1",
    y = "Principal Component 3") +
  theme_minimal() +
  scale_color_discrete(name = "Cluster") +
  theme(legend.position = "top")

library(plotly)
plot_ly(pca_df, x = ~PC1, y = ~PC2, z = ~PC3, color = ~Cluster, type = 'scatter3d', mode = 'markers') %>%
  layout(title = "K-means Clusters vs PCA Components",
         scene = list(xaxis = list(title = "PC1"),
                      yaxis = list(title = "PC2"),
                      zaxis = list(title = "PC3")))


aggregate(data.c_lsc_noeduc, list(kc.4$cluster), mean)
aggregate(data.c_lsc_noeduc, list(kc.3$cluster), mean)


# -------------------------------------------------------------------------------------
# L I N E A R   D I S C R I M I N A N T   A N A L Y S I S   (LDA)
# Comparison: original variables vs principal components of PCA (without Education)
# Leave-One-Out validation (LOOCV) + graphs 
# -------------------------------------------------------------------------------------

library(caret)
library(MASS)
library(ggplot2)
library(reshape2)
set.seed(1234)

# -----------------------------
# LDA ON ORIGINAL VARIABLES
# -----------------------------

# Dataset with standardized variables (withou Education) and K-means clusters as target
data_lda_orig <- data.frame(data.c_lsc_noeduc, Cluster = factor(kc.4$cluster))

# LOOCV = Leave-One-Out Cross Validation
trainControlLOO <- trainControl(method = "LOOCV")

# LDA model with LOOCV
lda_model_orig <- train(Cluster ~ ., data = data_lda_orig,
                        method = "lda",
                        trControl = trainControlLOO)

# Output
print(lda_model_orig)
cm_orig <- confusionMatrix(lda_model_orig$pred$pred, lda_model_orig$pred$obs)
print(cm_orig)


# -----------------------------
# LDA ON COMPONENTI PRINCIPALI (PCA)
# -----------------------------

# Dataset with first 3 PC + cluster K-means
pca_df <- data.frame(
  PC1 = output_pca_noeduc$x[, 1],
  PC2 = output_pca_noeduc$x[, 2],
  PC3 = output_pca_noeduc$x[, 3],
  Cluster = factor(kc.4$cluster)
)

# LDA on PC with LOOCV
lda_model_pca <- train(Cluster ~ PC1 + PC2 + PC3,
                       data = pca_df,
                       method = "lda",
                       trControl = trainControlLOO)

# Output
print(lda_model_pca)
cm_pca <- confusionMatrix(lda_model_pca$pred$pred, lda_model_pca$pred$obs)
print(cm_pca)


# -----------------------------
# COMPARISON
# -----------------------------

# Accuracy
acc_orig <- lda_model_orig$results$Accuracy
acc_pca  <- lda_model_pca$results$Accuracy

cat("LDA Accuracy on original variables:", round(acc_orig, 3), "\n")
cat("LDA Accuracy on PC:", round(acc_pca, 3), "\n")

# -----------------------------
# GRAPHS 
# -----------------------------

# A) LDA on original variables – Projection LD1 vs LD2
lda_fit_orig <- lda(Cluster ~ ., data = data_lda_orig)
scores_orig <- predict(lda_fit_orig)$x
scores_df_orig <- data.frame(scores_orig, Cluster = data_lda_orig$Cluster)

ggplot(scores_df_orig, aes(x = LD1, y = LD2, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  stat_ellipse(type = "norm") +
  labs(title = "LDA on original variables: LD1 vs LD2",
       x = "LD1", y = "LD2") +
  theme_minimal()

# B) LDA on PC – Projection LD1 vs LD2
lda_fit_pca <- lda(Cluster ~ PC1 + PC2 + PC3, data = pca_df)
scores_pca <- predict(lda_fit_pca)$x
scores_df_pca <- data.frame(scores_pca, Cluster = pca_df$Cluster)

ggplot(scores_df_pca, aes(x = LD1, y = LD2, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  stat_ellipse(type = "norm") +
  labs(title = "LDA on PC: LD1 vs LD2",
       x = "LD1", y = "LD2") +
  theme_minimal()

# C) Barplot of discriminant coefficients
lda_coefs <- as.data.frame(lda_fit_orig$scaling)
lda_coefs$Variable <- rownames(lda_coefs)
lda_coefs_melt <- melt(lda_coefs, id.vars = "Variable", variable.name = "LD", value.name = "Coefficient")

ggplot(lda_coefs_melt, aes(x = Variable, y = Coefficient, fill = LD)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Variabiles weight in discriminants (LDA on original data)",
       x = "Variable", y = "Coefficient") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# D) Barplot of disriminat coefficients (PCA)
lda_coefs_pca <- as.data.frame(lda_fit_pca$scaling)
lda_coefs_pca$PC <- rownames(lda_coefs_pca)
lda_coefs_pca_melt <- melt(lda_coefs_pca, id.vars = "PC", variable.name = "LD", value.name = "Coefficient")

ggplot(lda_coefs_pca_melt, aes(x = PC, y = Coefficient, fill = LD)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Weight of components in discriminants (LDA su PCA)",
       x = "PC", y = "Coefficient") +
  theme_minimal()

# ---- 3D Graphs ----#
library(plotly)

lda_fit_orig <- lda(Cluster ~ ., data = data_lda_orig)
scores_orig <- predict(lda_fit_orig)$x
scores_df_orig <- data.frame(scores_orig, Cluster = data_lda_orig$Cluster)

# Plot 3D (LD1-LD2-LD3)
plot_ly(scores_df_orig, x = ~LD1, y = ~LD2, z = ~LD3,
        color = ~Cluster, colors = "Set1",
        type = "scatter3d", mode = "markers") %>%
  layout(title = "LDA (original variables): LD1 vs LD2 vs LD3",
         scene = list(xaxis = list(title = "LD1"),
                      yaxis = list(title = "LD2"),
                      zaxis = list(title = "LD3")))


# LDA on first 3 PC (PCA)
lda_fit_pca <- lda(Cluster ~ PC1 + PC2 + PC3, data = pca_df)
scores_pca <- predict(lda_fit_pca)$x
scores_df_pca <- data.frame(scores_pca, Cluster = pca_df$Cluster)

# 3D graph LDA – PCA
plot_ly(scores_df_pca, x = ~LD1, y = ~LD2, z = ~LD3,
        color = ~Cluster, colors = "Dark2",
        type = "scatter3d", mode = "markers") %>%
  layout(title = "LDA (PCA): LD1 vs LD2 vs LD3",
         scene = list(xaxis = list(title = "LD1"),
                      yaxis = list(title = "LD2"),
                      zaxis = list(title = "LD3")))
