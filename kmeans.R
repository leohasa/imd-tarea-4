# Cargar librerías necesarias
library(readxl)
library(ggplot2)
library(dplyr)


data <- read_excel("C:\\Users\\leoni\\Downloads\\base-de-datos-violencia-intrafamiliar-ano-2024_v3.xlsx")

variables_clustering <- c("VIC_EDAD", "VIC_ESCOLARIDAD", "VIC_EST_CIV", 
                          "VIC_GRUPET", "VIC_TRABAJA", "AGR_EDAD", 
                          "AGR_ESCOLARIDAD", "HEC_DEPTO", "HEC_MES")

data_kmeans <- data[, variables_clustering]

data_kmeans[is.na(data_kmeans)] <- -1

data_kmeans_filtered <- subset(data_kmeans, HEC_DEPTO != 99)

cat("Dimensiones del dataset filtrado:", dim(data_kmeans_filtered), "\n")

set.seed(123)
kmeans_final <- kmeans(data_kmeans_filtered, centers = 4, nstart = 10)

data_kmeans_filtered$Cluster <- kmeans_final$cluster

cat("\n=== CENTROIDES DE LOS CLUSTERS ===\n")
print(kmeans_final$centers)

cat("\n=== TAMAÑO DE CADA CLUSTER ===\n")
cluster_sizes <- table(data_kmeans_filtered$Cluster)
print(cluster_sizes)
print(prop.table(cluster_sizes) * 100)


cluster_3 <- subset(data_kmeans_filtered, Cluster == 3)
cat("\n=== ANÁLISIS DEL CLUSTER 3 ===\n")
cat("Tamaño:", nrow(cluster_3), "casos\n")
cat("Edad promedio víctima:", mean(cluster_3$VIC_EDAD), "años\n")
cat("Edad promedio agresor:", mean(cluster_3$AGR_EDAD), "años\n")

indices_cluster_3 <- which(data_kmeans_filtered$Cluster == 3)
data_original_cluster_3 <- data[indices_cluster_3, ]

cat("\nRelación víctima-agresor más frecuente:\n")
print(table(data_original_cluster_3$VIC_REL_AGR))

if (!dir.exists("graficos_kmeans")) {
  dir.create("graficos_kmeans")
}

# Gráfico 1: Edad víctima vs edad agresor (Cluster 3)
cluster_3_plot <- subset(cluster_3, AGR_EDAD != 99)

png("graficos_kmeans/cluster3_edad_victima_vs_agresor.png", 
    width = 10, height = 7, units = "in", res = 300)
plot(cluster_3_plot$VIC_EDAD, cluster_3_plot$AGR_EDAD,
     pch = 19, col = rgb(0.9, 0.3, 0.2, 0.5),
     xlab = "Edad de la Víctima", ylab = "Edad del Agresor",
     main = "Cluster 3: Edad Víctima vs Edad Agresor\n(Excluyendo edad ignorada)",
     cex.lab = 1.2, cex.main = 1.3, font.main = 2)
grid()
dev.off()

# Gráfico 2: Distribución de edad de víctimas (Cluster 3)
png("graficos_kmeans/cluster3_distribucion_edad_victimas.png", 
    width = 10, height = 7, units = "in", res = 300)
hist(cluster_3$VIC_EDAD, breaks = 30, col = rgb(0.2, 0.6, 0.8, 0.7),
     border = "black", xlab = "Edad de la Víctima", ylab = "Frecuencia",
     main = "Cluster 3: Distribución de Edad de Víctimas",
     cex.lab = 1.2, cex.main = 1.3, font.main = 2)
abline(v = mean(cluster_3$VIC_EDAD), col = "red", lwd = 2, lty = 2)
legend("topright", legend = paste("Media:", round(mean(cluster_3$VIC_EDAD), 1), "años"),
       col = "red", lwd = 2, lty = 2, cex = 1.1)
dev.off()

# Gráfico 3: Comparación de todos los clusters (Edad víctima vs agresor)
colores <- c("#3498db", "#e74c3c", "#2ecc71", "#f39c12")

png("graficos_kmeans/todos_clusters_edad_comparacion.png", 
    width = 12, height = 8, units = "in", res = 300)
plot(NULL, xlim = c(0, 100), ylim = c(0, 100),
     xlab = "Edad de la Víctima", ylab = "Edad del Agresor",
     main = "Edad Víctima vs Edad Agresor por Cluster",
     cex.lab = 1.2, cex.main = 1.4, font.main = 2)

for (i in 1:4) {
  cluster_data <- subset(data_kmeans_filtered, 
                         Cluster == i & AGR_EDAD != 99 & VIC_EDAD != 99)
  points(cluster_data$VIC_EDAD, cluster_data$AGR_EDAD,
         pch = 19, col = adjustcolor(colores[i], alpha.f = 0.3), cex = 0.5)
}

# Agregar centroides
for (i in 1:4) {
  centroid <- kmeans_final$centers[i, ]
  if (centroid["AGR_EDAD"] != 99) {
    points(centroid["VIC_EDAD"], centroid["AGR_EDAD"],
           pch = 8, col = "black", cex = 3, lwd = 2)
  }
}

legend("topleft", legend = paste("Cluster", 0:3),
       col = colores, pch = 19, cex = 1.1, pt.cex = 1.5)
grid()
dev.off()

# Gráfico 4: Distribución de casos por cluster
png("graficos_kmeans/distribucion_clusters.png", 
    width = 10, height = 7, units = "in", res = 300)
barplot(cluster_sizes, col = colores, border = "black",
        names.arg = paste("Cluster", 0:3),
        xlab = "Cluster", ylab = "Número de Casos",
        main = "Distribución de Casos por Cluster",
        cex.lab = 1.2, cex.main = 1.4, font.main = 2)
grid(nx = NA, ny = NULL)
dev.off()
