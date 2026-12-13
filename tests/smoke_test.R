# Ejecutar desde la raíz: Rscript tests/smoke_test.R
source("src/simulator.R", encoding = "UTF-8")
semilla <- 1001
azar <- list(familias = mi_uniforme(n_semanas), viviendas = mi_uniforme(n_semanas))
for (p in politicas) {
  r <- simular_mercado(p, 2001, azar)
  f <- r$familias; v <- r$viviendas; h <- r$historial
  stopifnot(nrow(h) == n_semanas,
            all(f$estado %in% c("buscando", "en_tramite", "compro", "desistio")),
            all(v$estado %in% c("disponible", "reservada", "vendida")),
            sum(f$estado == "compro") == sum(v$estado == "vendida"),
            sum(f$estado == "en_tramite") == sum(v$estado == "reservada"),
            all(h$buscando + h$en_tramite + h$compraron + h$desistieron == 5 + cumsum(h$familias_nuevas)),
            all(h$disponibles + h$reservadas + h$vendidas == 3 + cumsum(h$viviendas_nuevas)),
            all(v$precio > 0),
            isTRUE(all.equal(r$resumen$gasto_publico, sum(f$ayuda[f$estado == "compro"]))))
  if (p %in% c("base", "rebaja_precios", "mas_viviendas")) stopifnot(r$resumen$gasto_publico == 0)
  r2 <- simular_mercado(p, 2001, azar)
  stopifnot(identical(r, r2))
  cat("OK:", p, "\n")
}
cat("All smoke tests passed.\n")
