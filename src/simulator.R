source("src/Generadores_funciones.R", encoding = "UTF-8")

# VERSIÓN 9 DE BÚSQUEDA SIMULTÁNEA: COMPARACIÓN DE POLÍTICAS DE VIVIENDA

# En esta última versión vamos a estudiar cómo cambiaría nuestro mercado inmobiliario si aplicásemos diferentes políticas de vivienda. Hasta ahora simulábamos siempre un único mercado con unos parámetros determinados, pero ahora vamos a repetir
# la simulación bajo distintas condiciones y comparar los resultados. Conservamos los mecanismos de la V8: llegadas de familias y viviendas, precios dinámicos, búsqueda parcialmente informada, trámites, fracasos y desistimientos.

# Primero fijamos los parámetros comunes a todos los escenarios. Todos estos valores siguen siendo provisionales y no están calibrados con datos reales.

n_semanas <- 208
lambda_familias <- 2
lambda_viviendas <- 1.5
p_fracaso <- 0.30

p0 <- 0.005
incremento <- 0.0015
p_max <- 0.15

subida_semanal <- 0.005
bajada_semanal <- 0.005
descuento_antiguedad <- 0.002
umbral_antiguedad <- 12
margen_desequilibrio <- 1.20

q <- 0.70

# Ahora introducimos los parámetros de las políticas que queremos estudiar. Suponemos que podemos reducir los precios iniciales un 10%, conceder ayudas relacionadas con los ingresos, dar una ayuda fija o aumentar la oferta de viviendas.

rebaja <- 0.10
ayuda_maxima <- 30000
renta_limite <- 50000
ayuda_universal <- 15000
incremento_oferta <- 0.25

# Guardamos los escenarios que vamos a comparar. El primero representa el mercado sin ninguna intervención y nos servirá
# de referencia para estudiar los efectos de las cuatro políticas.

politicas <- c("base", "rebaja_precios", "ayuda_renta",
               "ayuda_universal", "mas_viviendas")

# CÁLCULO DE LAS AYUDAS:

# Creamos una función sencilla que calcule qué ayuda le correspondería a una familia dependiendo de sus ingresos y de la política que estamos simulando. La ayuda se añade a su capacidad de compra, pero suponemos que solo se paga realmente si consigue completar la compraventa.

calcular_ayuda <- function(ingresos, politica){
  
  # En la ayuda por renta suponemos que las familias con ingresos muy bajos pueden recibir hasta 30000 euros. La ayuda disminuye conforme aumentan sus ingresos y desaparece cuando alcanzan el límite de 50000 euros.
  
  if(politica == "ayuda_renta"){
    return(ayuda_maxima * pmax(0, 1 - ingresos/renta_limite))
  }
  
  # En la ayuda universal todas las familias reciben la misma cantidad, independientemente de sus ingresos, si finalmente compran.
  
  if(politica == "ayuda_universal"){
    return(rep(ayuda_universal, length(ingresos)))
  }
  
  # En el resto de escenarios no hay ninguna ayuda directa a las familias.
  
  return(rep(0, length(ingresos)))
}

# GENERACIÓN DE FAMILIAS Y VIVIENDAS:

# Conservamos las dos funciones de la V8 para que las características de las familias y las viviendas se generen de la misma manera en todos los escenarios.

generar_familias <- function(n, semana, primer_id){
  
  if(n == 0){return(NULL)}
  
  miembros <- replicate(n, mi_discreta(1:5, c(0.22, 0.30, 0.23, 0.17, 0.08)))
  
  ingresos <- mi_lognormal(n, log(38000), 0.35)
  ahorros <- replicate(n, mi_gamma_suma(2, 15000))
  
  presupuesto <- 3.5 * ingresos + ahorros
  
  data.frame(
    id = paste0("F", primer_id + seq_len(n) - 1),
    ingresos = ingresos,
    ahorros = ahorros,
    presupuesto = presupuesto,
    miembros = miembros,
    habitaciones_min = pmax(1L, ceiling(miembros/2)),
    semana_llegada = rep(semana, n),
    estado = rep("buscando", n),
    vivienda_reservada = rep(NA_integer_, n),
    fin_tramite = rep(NA_integer_, n),
    semana_compra = rep(NA_integer_, n),
    semana_desistimiento = rep(NA_integer_, n),
    semanas_buscando = rep(0L, n),
    n_fracasos = rep(0L, n),
    precio_compra = rep(NA_real_, n)
  )
}

generar_viviendas <- function(n, semana, primer_id){
  
  if(n == 0){return(NULL)}
  
  habitaciones <- replicate(n, mi_discreta(1:5, c(0.14, 0.32, 0.30, 0.18, 0.06)))
  
  precio <- 110000 * exp(0.22 * (habitaciones - 1) + mi_normal(n, 0, 0.25))
  
  data.frame(
    id = paste0("V", primer_id + seq_len(n) - 1),
    habitaciones = habitaciones,
    precio = precio,
    precio_inicial = precio,
    semana_entrada = rep(semana, n),
    estado = rep("disponible", n)
  )
}

# FUNCIÓN PRINCIPAL DE SIMULACIÓN:

# Como ahora queremos repetir todo nuestro mercado muchas veces, vamos a introducir el simulador dentro de una función. Esta recibirá la política que queremos estudiar y la semilla que utilizaremos en esa simulación. Así podremos ejecutar exactamente el mismo modelo bajo diferentes escenarios, sin tener que copiar todo el código una vez por cada política.

simular_mercado <- function(politica, semilla_sim, azar){
  
  # Fijamos la semilla al comenzar cada simulación para que sea reproducible.
  
  semilla <<- semilla_sim
  
  # Comenzamos con las mismas distribuciones de las versiones anteriores. Si estamos estudiando la política de aumentar la oferta, modificamos únicamente la tasa de entrada de viviendas de este escenario.
  
  lambda_v <- lambda_viviendas
  
  if(politica == "mas_viviendas"){
    lambda_v <- lambda_viviendas * (1 + incremento_oferta)
  }
  
  # MERCADO INICIAL:
  
  # Generamos las cinco familias y las tres viviendas iniciales, como en la V8.
  
  familias <- generar_familias(5, 0, 1)
  viviendas <- generar_viviendas(3, 0, 1)
  
  # Calculamos la ayuda correspondiente a las familias iniciales y la añadimos a su presupuesto de compra. Guardamos la ayuda por separado para poder calcular cuánto dinero público se ha pagado al finalizar las compraventas.
  
  familias$ayuda <- calcular_ayuda(familias$ingresos, politica)
  familias$presupuesto <- familias$presupuesto + familias$ayuda
  
  # Si aplicamos la política de rebaja de precios, reducimos el precio inicial de las viviendas un 10%. Después de esta rebaja, los precios podrán seguir cambiando con las mismas reglas de oferta y demanda de la V7.
  
  if(politica == "rebaja_precios"){
    
    viviendas$precio <- viviendas$precio * (1 - rebaja)
    viviendas$precio_inicial <- viviendas$precio
  }
  
  # Seguimos guardando las viviendas descartadas para cada familia. También creamos los contadores de trámites, fracasos y gasto público.
  
  descartadas <- vector("list", nrow(familias))
  
  tramites_iniciados <- 0L
  fracasos_totales <- 0L
  gasto_publico <- 0
  
  # Creamos un historial semanal para analizar cómo ha evolucionado este mercado. En esta versión nos interesan especialmente los indicadores que después utilizaremos para comparar las diferentes políticas.
  
  historial <- data.frame(
    semana = integer(),
    familias_nuevas = integer(),
    viviendas_nuevas = integer(),
    buscando = integer(),
    en_tramite = integer(),
    compraron = integer(),
    desistieron = integer(),
    disponibles = integer(),
    reservadas = integer(),
    vendidas = integer(),
    fracasos = integer(),
    precio_medio_disponibles = numeric()
  )
  
  # BUCLE PRINCIPAL DE LA SIMULACIÓN:
  
  # El funcionamiento del mercado sigue siendo el de la V8. La diferencia es que ahora todo ocurre dentro de esta función y algunas características dependen de la política que hemos seleccionado.
  
  for(semana in seq_len(n_semanas)){
    
    # FINALIZACIÓN DE LOS TRÁMITES:
    
    # Primero comprobamos si alguno de los trámites pendientes termina esta semana. Si fracasa, la familia vuelve al mercado y descarta esa vivienda. Si termina correctamente, guardamos la compra y su precio.
    
    for(i in seq_len(nrow(familias))){
      
      if(familias$estado[i] != "en_tramite"){next}
      if(familias$fin_tramite[i] > semana){next}
      
      j <- familias$vivienda_reservada[i]
      
      fracaso <- mi_bernoulli(p_fracaso) == 1
      
      if(fracaso){
        
        familias$estado[i] <- "buscando"
        familias$n_fracasos[i] <- familias$n_fracasos[i] + 1L
        
        viviendas$estado[j] <- "disponible"
        descartadas[[i]] <- c(descartadas[[i]], j)
        
        fracasos_totales <- fracasos_totales + 1L
        
      } else {
        
        familias$estado[i] <- "compro"
        familias$semana_compra[i] <- semana
        familias$precio_compra[i] <- viviendas$precio[j]
        
        viviendas$estado[j] <- "vendida"
        
        # Esta es una novedad importante de la V9: cuando una familia compra, sumamos la ayuda que le correspondía al gasto público total. Si un trámite fracasa, no pagamos la ayuda. Tampoco se paga  a las familias que terminan desistiendo.
        
        gasto_publico <- gasto_publico + familias$ayuda[i]
      }
      
      # Eliminamos la reserva porque el trámite ya ha terminado.
      
      familias$vivienda_reservada[i] <- NA_integer_
      familias$fin_tramite[i] <- NA_integer_
      
    } # FIN BUCLE TRÁMITES
    
    # LLEGADA DE NUEVAS FAMILIAS:
    
    # Generamos el número de familias nuevas mediante una Poisson y añadimos sus características al mercado, como en las versiones anteriores.
    
    n_nuevas_familias <- mi_poisson_u(azar$familias[semana], lambda_familias)
    
    if(n_nuevas_familias > 0){
      
      nuevas <- generar_familias(n_nuevas_familias, semana, nrow(familias) + 1)
      
      # Antes de incorporarlas calculamos sus ayudas y actualizamos sus presupuestos. De esta manera, las familias nuevas también pueden beneficiarse de la política.
      
      nuevas$ayuda <- calcular_ayuda(nuevas$ingresos, politica)
      nuevas$presupuesto <- nuevas$presupuesto + nuevas$ayuda
      
      familias <- rbind(familias, nuevas)
      
      descartadas <- c(descartadas,
                       replicate(n_nuevas_familias, integer(0), simplify = FALSE))
    }
    
    # LLEGADA DE NUEVAS VIVIENDAS:
    
    # Generamos cuántas viviendas entran al mercado esta semana. Utilizamos lambda_v, porque en el escenario de aumento de oferta esta tasa será un 25% mayor que en el mercado base.
    
    n_nuevas_viviendas <- mi_poisson_u(azar$viviendas[semana], lambda_v)
    
    if(n_nuevas_viviendas > 0){
      
      nuevas <- generar_viviendas(n_nuevas_viviendas, semana, nrow(viviendas) + 1)
      
      # Si estamos aplicando la política de rebaja de precios, también reducimos los precios iniciales de todas las viviendas nuevas que van llegando.
      
      if(politica == "rebaja_precios"){
        
        nuevas$precio <- nuevas$precio * (1 - rebaja)
        nuevas$precio_inicial <- nuevas$precio
      }
      
      viviendas <- rbind(viviendas, nuevas)
    }
    
    # ACTUALIZACIÓN DE LOS PRECIOS:
    
    # Seguimos utilizando la misma regla que en la V7 y la V8. Los precios de las viviendas disponibles pueden subir o bajar según la relación entre la demanda y la oferta del mercado.
    
    demanda <- sum(familias$estado == "buscando")
    oferta <- sum(viviendas$estado == "disponible")
    
    cambio_mercado <- 0
    
    if(demanda > margen_desequilibrio * oferta){
      cambio_mercado <- subida_semanal
    } else if(oferta > margen_desequilibrio * demanda){
      cambio_mercado <- -bajada_semanal
    }
    
    disponibles <- which(viviendas$estado == "disponible")
    
    for(j in disponibles){
      
      semanas_en_venta <- semana - viviendas$semana_entrada[j]
      
      # Si la vivienda lleva al menos 12 semanas desde su llegada, aplicamos también el descuento por antigüedad.
      
      if(semanas_en_venta >= umbral_antiguedad){
        descuento <- descuento_antiguedad
      } else {
        descuento <- 0
      }
      
      variacion <- cambio_mercado - descuento
      
      if(variacion != 0){
        viviendas$precio[j] <- viviendas$precio[j] * (1 + variacion)
      }
      
    } # FIN BUCLE PRECIOS
    
    # Calculamos el precio medio de las viviendas disponibles. Si no queda ninguna, no podemos calcular el promedio y lo dejamos como NA.
    
    if(length(disponibles) > 0){
      precio_medio_disponibles <- mean(viviendas$precio[disponibles])
    } else {
      precio_medio_disponibles <- NA_real_
    }
    
    # BÚSQUEDA PARCIALMENTE INFORMADA:
    
    # Seguimos utilizando el mecanismo de la V8. Cada familia que busca vivienda puede visitar como máximo una por semana. Con probabilidad q elegirá entre las compatibles, si las hay, y en el resto de situaciones elegirá entre todas las opciones disponibles.
    
    solicitudes <- data.frame(
      familia = integer(),
      vivienda = integer()
    )
    
    for(i in seq_len(nrow(familias))){
      
      if(familias$estado[i] != "buscando"){next}
      
      familias$semanas_buscando[i] <- familias$semanas_buscando[i] + 1L
      
      # Primero seleccionamos las viviendas disponibles que esta familia no ha descartado definitivamente.
      
      opciones <- which(viviendas$estado == "disponible" &
                          !(seq_len(nrow(viviendas)) %in% descartadas[[i]]))
      
      if(length(opciones) == 0){next}
      
      # Ahora obtenemos el subconjunto de viviendas compatibles, comprobando que entren dentro del presupuesto de la familia y que tengan suficientes habitaciones.
      
      compatibles <- opciones[
        viviendas$precio[opciones] <= familias$presupuesto[i] &
          viviendas$habitaciones[opciones] >= familias$habitaciones_min[i]
      ]
      
      # Si existen viviendas compatibles, la familia realizará una búsqueda informada con probabilidad q. En caso contrario, elige al azar entre todas las opciones que todavía puede visitar.
      
      if(length(compatibles) > 0 && mi_bernoulli(q) == 1){
        
        j <- compatibles[mi_uniforme_discreta(1, length(compatibles))]
        
      } else {
        
        j <- opciones[mi_uniforme_discreta(1, length(opciones))]
      }
      
      # Comprobamos finalmente si la vivienda visitada cumple los requisitos. Aunque hayamos realizado una visita aleatoria, puede resultar compatible.
      
      precio_ok <- viviendas$precio[j] <= familias$presupuesto[i]
      habitaciones_ok <- viviendas$habitaciones[j] >= familias$habitaciones_min[i]
      
      if(precio_ok && habitaciones_ok){
        
        solicitudes <- rbind(
          solicitudes,
          data.frame(familia = i, vivienda = j)
        )
        
      } else {
        
        # Si no tiene suficientes habitaciones, la familia la descarta definitivamente. Si únicamente resulta demasiado cara, podrá volver a visitarla en el futuro, porque su precio todavía puede cambiar.
        
        if(!habitaciones_ok){
          descartadas[[i]] <- c(descartadas[[i]], j)
        }
      }
      
    } # FIN BUCLE FAMILIAS
    
    # ADJUDICACIÓN E INICIO DE TRÁMITES:
    
    # Resolvemos las solicitudes una vez que todas las familias han visitado sus viviendas. Si varias familias solicitan la misma, sorteamos un ganador.
    
    for(j in unique(solicitudes$vivienda)){
      
      candidatos <- solicitudes$familia[solicitudes$vivienda == j]
      
      ganador <- candidatos[mi_uniforme_discreta(1, length(candidatos))]
      
      duracion <- mi_uniforme_discreta(1, 3)
      
      familias$estado[ganador] <- "en_tramite"
      familias$vivienda_reservada[ganador] <- j
      familias$fin_tramite[ganador] <- semana + duracion
      
      viviendas$estado[j] <- "reservada"
      
      tramites_iniciados <- tramites_iniciados + 1L
      
    } # FIN BUCLE ADJUDICACIONES
    
    # DESISTIMIENTO:
    
    # Por último comprobamos si alguna familia que sigue buscando decide desistir. Mantenemos el mismo mecanismo de probabilidad creciente de las versiones anteriores.
    
    for(i in seq_len(nrow(familias))){
      
      if(familias$estado[i] != "buscando"){next}
      
      k <- familias$semanas_buscando[i]
      
      p_desistir <- min(p0 + incremento * (k - 1), p_max)
      
      if(mi_bernoulli(p_desistir) == 1){
        
        familias$estado[i] <- "desistio"
        familias$semana_desistimiento[i] <- semana
      }
      
    } # FIN BUCLE DESISTIMIENTO
    
    # HISTORIAL SEMANAL:
    
    # Guardamos la evolución del mercado de esta política. Esto nos permitirá estudiar posteriormente cómo cambian las compras, los desistimientos y el número de viviendas disponibles.
    
    n_buscando <- sum(familias$estado == "buscando")
    n_tramites <- sum(familias$estado == "en_tramite")
    n_compras <- sum(familias$estado == "compro")
    n_desistieron <- sum(familias$estado == "desistio")
    
    n_disponibles <- sum(viviendas$estado == "disponible")
    n_reservadas <- sum(viviendas$estado == "reservada")
    n_vendidas <- sum(viviendas$estado == "vendida")
    
    historial <- rbind(
      historial,
      data.frame(
        semana = semana,
        familias_nuevas = n_nuevas_familias,
        viviendas_nuevas = n_nuevas_viviendas,
        buscando = n_buscando,
        en_tramite = n_tramites,
        compraron = n_compras,
        desistieron = n_desistieron,
        disponibles = n_disponibles,
        reservadas = n_reservadas,
        vendidas = n_vendidas,
        fracasos = fracasos_totales,
        precio_medio_disponibles = precio_medio_disponibles
      )
    )
    
  } # FIN BUCLE SIMULACIÓN
  
  # RESULTADOS DE UNA POLÍTICA:
  
  # Una vez terminadas las 208 semanas, calculamos los indicadores principales para estudiar cómo ha funcionado esta política.
  
  compradoras <- familias$estado == "compro"
  n_compras <- sum(compradoras)
  
  # Calculamos el tiempo hasta la compra restando la semana de llegada a la semana en la que se completó la compraventa.
  
  tiempo_compra <- familias$semana_compra - familias$semana_llegada
  
  # Calculamos el tiempo medio hasta comprar y el precio medio de las compras. Solo podemos calcular estas medias si al menos una familia ha comprado.
  
  if(n_compras > 0){
    
    tiempo_medio_compra <- mean(tiempo_compra[compradoras])
    precio_medio_venta <- mean(familias$precio_compra[compradoras])
    
  } else {
    
    tiempo_medio_compra <- NA_real_
    precio_medio_venta <- NA_real_
  }
  
  # Finalmente guardamos un resumen de esta simulación. Añadimos el nombre de la política para identificar sus resultados cuando ejecutemos varios escenarios o distintas réplicas.
  
  resumen <- data.frame(
    politica = politica,
    compras = n_compras,
    tasa_compra = mean(compradoras),
    desistieron = sum(familias$estado == "desistio"),
    tasa_desistimiento = mean(familias$estado == "desistio"),
    tiempo_medio_compra = tiempo_medio_compra,
    precio_medio_venta = precio_medio_venta,
    gasto_publico = gasto_publico,
    buscando_final = sum(familias$estado == "buscando"),
    tramite_final = sum(familias$estado == "en_tramite"),
    viviendas_disponibles = sum(viviendas$estado == "disponible")
  )
  
  # La función devuelve el resumen y los datos completos del mercado. Utilizamos una lista porque queremos devolver varios objetos a la vez.
  
  return(list(
    resumen = resumen,
    familias = familias,
    viviendas = viviendas,
    historial = historial
  ))
  
} # FIN FUNCIÓN SIMULAR MERCADO


