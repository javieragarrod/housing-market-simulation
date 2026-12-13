# Ejecutar desde la raíz del repositorio.
source("src/simulator.R", encoding = "UTF-8")

# COMPARACIÓN DE POLÍTICAS: MONTE CARLO CON NÚMEROS COMUNES Y ANTITÉTICOS

# Ahora vamos a aplicar dos técnicas de reducción de varianza que hemos visto
# en clase. Primero, utilizaremos números aleatorios comunes para que las distintas
# políticas compartan las uniformes con las que generamos las llegadas semanales.
# Después, para cada conjunto de uniformes, construiremos otro usando 1-U.
# Esto nos permitirá trabajar con parejas de simulaciones antitéticas.

# El valor por defecto reproduce la configuración de la V9 archivada.
# Para una ejecución rápida, Rscript run_experiment.R 2
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || (length(args) == 1L && !grepl("^[0-9]+$", args[1]))) {
  stop("Uso: Rscript run_experiment.R [numero_de_parejas >= 2]")
}
n_replicas <- if (length(args)) suppressWarnings(as.integer(args[1])) else 100L
if (is.na(n_replicas) || n_replicas < 2L) stop("Se requieren al menos dos parejas.")

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/results", recursive = TRUE, showWarnings = FALSE)

# Como cada réplica tiene dos simulaciones (la original y la antitética),
# y tenemos cinco políticas, necesitaremos guardar todos esos resultados.

resultados_mc <- vector("list", n_replicas * 2 * length(politicas))

pos <- 1

# Para ver cuánto tarda en ejecutar nuestro programa, vamos a medir el tiempo de ejecución

inicio_mc <- proc.time()

for(r in seq_len(n_replicas)){
  
  # Primero fijamos una semilla y generamos las uniformes que determinarán
  # las llegadas de familias y viviendas durante las 208 semanas.
  
  semilla <- 1000 + r
  
  azar <- list(
    familias = mi_uniforme(n_semanas),
    viviendas = mi_uniforme(n_semanas)
  )
  
  # Ahora construimos las uniformes antitéticas. Recordemos que si U sigue
  # una uniforme entre 0 y 1, entonces 1-U también tiene esa distribución.
  
  azar_antitetico <- list(
    familias = 1 - azar$familias,
    viviendas = 1 - azar$viviendas
  )
  
  # Guardamos los dos conjuntos para recorrerlos de la misma manera.
  
  parejas <- list(azar, azar_antitetico)
  
  for(lado in 1:2){
    
    # Para cada conjunto de uniformes ejecutamos las cinco políticas.
    # Todas reciben exactamente las mismas uniformes de llegada.
    
    for(p in politicas){
      
      resultado <- simular_mercado(p, 2000 + r, parejas[[lado]])$resumen
      
      resultado$replica <- r
      resultado$lado <- lado
      
      resultados_mc[[pos]] <- resultado
      
      pos <- pos + 1
    }
  }
}

# Unimos los resultados en un solo dataframe, como en nuestro código anterior.

mc <- do.call(rbind, resultados_mc)
rownames(mc) <- NULL

# Para aplicar los antitéticos, calculamos primero la media de los dos resultados
# de cada pareja. No vamos a tratar las dos ejecuciones de cada pareja como
# observaciones independientes, porque las hemos construido por parejas.

indicadores <- c("compras", "tasa_compra", "tasa_desistimiento",
                 "tiempo_medio_compra", "precio_medio_venta", "gasto_publico")

medias_parejas <- aggregate(
  mc[, indicadores],
  by = list(politica = mc$politica, replica = mc$replica),
  FUN = function(x) if(all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
)

# Ahora calculamos el resultado medio de cada política utilizando
# las medias de las parejas antitéticas.

medias <- aggregate(
  medias_parejas[, indicadores],
  by = list(politica = medias_parejas$politica),
  FUN = function(x) if(all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
)

cat("\nRESULTADOS MEDIOS DE LAS PAREJAS ANTITÉTICAS:\n")
print(medias)

# COMPARACIÓN RESPECTO AL MERCADO BASE:

# Queremos conocer cuántas compras adicionales produce cada política.
# Para ello, comparamos cada simulación con el mercado base que ha utilizado
# las mismas uniformes, tanto en la réplica original como en la antitética.

base_mc <- mc[mc$politica == "base",
              c("replica", "lado", "compras")]

names(base_mc)[3] <- "compras_base"

diferencias <- merge(mc, base_mc, by = c("replica", "lado"))

diferencias$compras_adicionales <- diferencias$compras - diferencias$compras_base

# Calculamos primero la media de las dos diferencias de cada pareja.

diferencias_parejas <- aggregate(
  compras_adicionales ~ politica + replica,
  data = diferencias,
  FUN = mean
)

# Finalmente obtenemos las compras adicionales medias de cada política
# respecto al mercado base.

compras_adicionales <- aggregate(
  compras_adicionales ~ politica,
  data = diferencias_parejas,
  FUN = mean
)

cat("\nCOMPRAS ADICIONALES MEDIAS RESPECTO AL MERCADO BASE:\n")
print(compras_adicionales)

# INTERVALOS DE CONFIANZA:

# Como ahora tenemos una muestra de n_replicas diferencias medias por política,
# podemos calcular intervalos de confianza para estudiar la precisión
# de nuestras estimaciones.

cat("\nINTERVALOS DE CONFIANZA DEL 95% PARA COMPRAS ADICIONALES:\n")

for(p in politicas){
  
  datos <- diferencias_parejas$compras_adicionales[
    diferencias_parejas$politica == p
  ]
  
  media <- mean(datos)
  
  error <- qt(0.975, length(datos) - 1) *
    sd(datos) / sqrt(length(datos))
  
  cat(p, ": media =", round(media, 2),
      " IC = [", round(media - error, 2), ",",
      round(media + error, 2), "]\n")
}

# REPRESENTACIÓN GRÁFICA:

# Representamos las compras medias de las distintas políticas.
# Cada valor procede de las medias de nuestras parejas antitéticas.

# GRÁFICAS PARA EL INFORME:

# Vamos a guardar las compras medias que ya hemos calculado, utilizando colores distintos para identificar cada política.



nombres_politicas <- c("Base", "Rebaja de precios", "Ayuda por renta",
                       "Ayuda universal", "Más viviendas")
orden_politicas <- c("base", "rebaja_precios", "ayuda_renta",
                      "ayuda_universal", "mas_viviendas")
colores_politicas <- c("#8295A6", "#E1A34B", "#4F8DB8",
                       "#9D7AB8", "#29977F")

orden <- match(orden_politicas, medias$politica)

pdf("outputs/figures/v9_compras_medias.pdf", width = 9, height = 5.8)
par(mar = c(8, 5, 4, 2))
barras <- barplot(medias$compras[orden],
                 names.arg = nombres_politicas, las = 2,
                 col = colores_politicas, border = NA,
                 ylim = c(0, max(medias$compras) * 1.15),
                 ylab = "Número medio de compras",
                 main = "Compras medias por política")
text(barras, medias$compras[orden],
     labels = round(medias$compras[orden], 1), pos = 3, cex = 0.9)
dev.off()

# También comparamos las tasas medias de desistimiento de cada escenario. Las expresamos en porcentaje para que la interpretación sea más sencilla.

pdf("outputs/figures/v9_desistimientos.pdf", width = 9, height = 5.8)
par(mar = c(8, 5, 4, 2))
tasas <- 100 * medias$tasa_desistimiento[orden]
barras <- barplot(tasas, names.arg = nombres_politicas, las = 2,
                 col = colores_politicas, border = NA,
                 ylim = c(0, max(tasas) * 1.2),
                 ylab = "Tasa media de desistimiento (%)",
                 main = "Desistimiento por política")
text(barras, tasas, labels = paste0(round(tasas, 1), "%"), pos = 3, cex = 0.9)
dev.off()

# Finalmente representamos las compras adicionales respecto al mercado base junto con sus intervalos de confianza del 95%. Utilizamos las diferencias medias de cada pareja antitética, como hemos hecho para calcular los resultados.

politicas_comparadas <- orden_politicas[-1]
nombres_comparadas <- nombres_politicas[-1]
medias_diferencias <- numeric(length(politicas_comparadas))
limite_inferior <- numeric(length(politicas_comparadas))
limite_superior <- numeric(length(politicas_comparadas))

for(i in seq_along(politicas_comparadas)){
  datos <- diferencias_parejas$compras_adicionales[
    diferencias_parejas$politica == politicas_comparadas[i]
  ]
  medias_diferencias[i] <- mean(datos)
  error <- qt(0.975, length(datos) - 1) * sd(datos) / sqrt(length(datos))
  limite_inferior[i] <- medias_diferencias[i] - error
  limite_superior[i] <- medias_diferencias[i] + error
}

pdf("outputs/figures/v9_compras_intervalos.pdf", width = 9, height = 5.6)
par(mar = c(5, 12, 4, 2))
posiciones <- seq_along(politicas_comparadas)
plot(medias_diferencias, posiciones, xlim = range(c(0, limite_inferior,
                                                  limite_superior)) + c(-2, 2),
     ylim = c(0.5, length(posiciones) + 0.5),
     pch = 16, cex = 1.3, yaxt = "n", ylab = "",
     xlab = "Compras adicionales medias respecto al mercado base",
     main = "Compras adicionales e intervalos del 95%",
     col = colores_politicas[-1])
axis(2, at = posiciones, labels = nombres_comparadas, las = 1, tick = FALSE)
abline(v = 0, lty = 2, col = "#8295A6")
segments(limite_inferior, posiciones, limite_superior, posiciones,
         lwd = 2.4, col = colores_politicas[-1])
segments(limite_inferior, posiciones - 0.12,
         limite_inferior, posiciones + 0.12,
         lwd = 2, col = colores_politicas[-1])
segments(limite_superior, posiciones - 0.12,
         limite_superior, posiciones + 0.12,
         lwd = 2, col = colores_politicas[-1])
points(medias_diferencias, posiciones, pch = 16,
       cex = 1.3, col = colores_politicas[-1])
dev.off()


# Exportación de resultados: no se sobrescriben los CSV históricos.
write.csv(medias, "outputs/results/medias_v9_final.csv", row.names = FALSE)
write.csv(diferencias_parejas, "outputs/results/diferencias_parejas_v9_final.csv", row.names = FALSE)
write.csv(compras_adicionales, "outputs/results/compras_adicionales_v9_final.csv", row.names = FALSE)
write.csv(mc, "outputs/results/replicas_raw.csv", row.names = FALSE)
cat("\nTiempo de ejecución (segundos):", (proc.time() - inicio_mc)[["elapsed"]], "\n")
