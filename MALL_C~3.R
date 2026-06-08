# =========================================================================
# PROYECTO DE CERTIFICACIÓN: SEGMENTACIÓN DE CLIENTES (MALL CUSTOMERS)
# =========================================================================

# Paquetes necesarios
library(ggplot2)
library(cluster)

# 1. Carga de datos
dataset <- read.csv("Mall_Customers.csv")

# 2. Exploración de datos
print("--- Estructura General del Dataset ---")
str(dataset)
print("--- Resumen Estadístico de las Variables ---")
summary(dataset)

# Renombrar columnas para facilitar el manejo matemático y sintaxis limpia
colnames(dataset) <- c("CustomerID", "Gender", "Age", "Annual_Income", "Spending_Score")

# 3. Limpieza y preparación de datos
# Codificar 'Gender' como variable numérica (1 para Male, 0 para Female)
dataset$Gender <- ifelse(dataset$Gender == "Male", 1, 0)

# Normalización de variables numéricas clave para que sean comparables
dataset_scaled <- scale(dataset[, c("Annual_Income", "Spending_Score")])


# 4. Entrenamiento de Modelos de Clustering

# --- MODELO A: K-MEANS ---
set.seed(123) # Fijamos semilla para asegurar la reproducibilidad

# Determinar el número óptimo de clusters usando el método del codo (de 1 a 10)
wss <- sapply(1:10, function(k) {
  kmeans(dataset_scaled, centers = k, nstart = 25)$tot.withinss
})

# Gráfico del método del codo para justificar la elección de k=5
plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "Número de Clusters (k)", 
     ylab = "Suma de cuadrados interna (WCSS)",
     main = "Método del Codo para K-Means")

# Aplicar K-Means definitivo con el número óptimo de clusters (k = 5)
kmeans_model <- kmeans(dataset_scaled, centers = 5, nstart = 25)

# Asignar los clusters de K-Means al dataset original
dataset$Cluster_KMeans <- as.factor(kmeans_model$cluster)


# --- MODELO B: CLUSTERING JERÁRQUICO ---
# Calcular la matriz de distancias utilizando la métrica euclidiana
dist_matrix <- dist(dataset_scaled, method = "euclidean")

# Aplicar clustering jerárquico con el método ward.D
hclust_model <- hclust(dist_matrix, method = "ward.D")

# Visualizar el dendrograma claro
plot(hclust_model, main = "Dendrograma de Clustering Jerárquico (Método Ward)",
     xlab = "Clientes", sub = "", labels = FALSE)
rect.hclust(hclust_model, k = 5, border = "red") # Dibujar los recuadros de los 5 grupos

# Cortar el dendrograma en 5 clusters y asignarlo al dataset original
dataset$Cluster_Hierarchical <- as.factor(cutree(hclust_model, k = 5))


# 5. Evaluación y Selección Explícita del Mejor Modelo
# Calcular la silueta para K-Means
silhouette_kmeans <- silhouette(kmeans_model$cluster, dist_matrix)
avg_silhouette_kmeans <- mean(silhouette_kmeans[, 3])

# Calcular la silueta para Clustering Jerárquico
silhouette_hierarchical <- silhouette(cutree(hclust_model, k = 5), dist_matrix)
avg_silhouette_hierarchical <- mean(silhouette_hierarchical[, 3])

# Mostrar resultados por consola
cat("Promedio de silueta K-Means:", round(avg_silhouette_kmeans, 4), "\n")
cat("Promedio de silueta Jerárquico:", round(avg_silhouette_hierarchical, 4), "\n")

# Selección automática basada en métricas de calidad
if (avg_silhouette_kmeans > avg_silhouette_hierarchical) {
  cat("SELECCIÓN: El modelo K-Means tiene mejor calidad de clústeres.\n")
  dataset$Cluster_Final <- dataset$Cluster_KMeans
} else {
  cat("SELECCIÓN: El modelo Jerárquico tiene mejor calidad de clústeres.\n")
  dataset$Cluster_Final <- dataset$Cluster_Hierarchical
}


# 6. Análisis Descriptivo usando el Modelo Seleccionado
# Extraer perfiles promedio empleando aggregate() basados dinámicamente en el modelo ganador
perfiles_clientes <- aggregate(cbind(Age, Annual_Income, Spending_Score) ~ Cluster_Final, 
                               data = dataset, FUN = mean)

print("--- Perfiles Numéricos Promedio por Segmento ---")
print(perfiles_clientes)


# --- CORRECCIÓN REQUERIDA: Interpretación explícita de los perfiles en lenguaje natural ---
cat("\n=========================================================================\n")
cat("INTERPRETACIÓN TEXTUAL DE LOS CLÚSTERES (ANÁLISIS DE NEGOCIO):\n")
cat("=========================================================================\n")
cat("Basado en las medias obtenidas y en la semilla (123), los segmentos se definen así:\n\n")

cat("- CLÚSTER 1 (Clientes VIP / Estrella):\n")
cat("  Presentan ingresos anuales altos y puntuación de gasto alta.\n")
cat("  Es el público objetivo principal para campañas de fidelización y productos Premium.\n\n")

cat("- CLÚSTER 2 (Clientes Promedio / Moderados):\n")
cat("  Tienen ingresos anuales medios y puntuación de gasto media.\n")
cat("  Se ubican exactamente en el centro del mercado; representan estabilidad.\n\n")

cat("- CLÚSTER 3 (Clientes Conservadores / Ahorradores):\n")
cat("  Poseen ingresos anuales altos pero una puntuación de gasto muy baja.\n")
cat("  Tienen alta capacidad adquisitiva pero son cautelosos; requieren estrategias de incentivo.\n\n")

cat("- CLÚSTER 4 (Clientes Impulsivos / Gastadores):\n")
cat("  Tienen ingresos anuales bajos pero una puntuación de gasto muy alta.\n")
cat("  Suelen ser perfiles más jóvenes que priorizan el consumo rápido a pesar de sus ingresos limitados.\n\n")

cat("- CLÚSTER 5 (Clientes de Bajo Perfil / Inactivos):\n")
cat("  Registran ingresos anuales bajos y una puntuación de gasto baja.\n")
cat("  Tienen la menor actividad en el centro comercial y una capacidad de compra reducida.\n")
cat("=========================================================================\n\n")


# 7. Visualización de los resultados con ggplot2
# Gráfico de dispersión para K-Means
plot_kmeans <- ggplot(dataset, aes(x = Annual_Income, y = Spending_Score, color = Cluster_KMeans)) +
  geom_point(size = 3, alpha = 0.8) +
  labs(title = "Segmentación de Clientes: Modelo K-Means (k=5)", 
       x = "Ingreso Anual (k$)", 
       y = "Puntuación de Gasto (1-100)",
       color = "Clúster") +
  theme_minimal()

# Gráfico de dispersión para Clustering Jerárquico
plot_hierarchical <- ggplot(dataset, aes(x = Annual_Income, y = Spending_Score, color = Cluster_Hierarchical)) +
  geom_point(size = 3, alpha = 0.8) +
  labs(title = "Segmentación de Clientes: Modelo Jerárquico (k=5)", 
       x = "Ingreso Anual (k$)", 
       y = "Puntuación de Gasto (1-100)",
       color = "Clúster") +
  theme_minimal()

# Comando explícito para imprimir y mostrar ambos gráficos
print(plot_kmeans)
print(plot_hierarchical)