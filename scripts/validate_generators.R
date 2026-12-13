# GENERACIÓN DE VARIABLES ALEATORIAS PARA SIMULAR MERCADO INMOBILIARIO

# Este archivo es independiente de las versiones de nuestro mercado inmobiliario. La idea es generar las variables aleatorias que utilizamos a lo largo del código usando los métodos vistos en clase, para entender de dónde salen en lugar de utilizar directamente las funciones de R. También compararemos distintas formas de generar una misma distribución.

# Todos los métodos utilizan las uniformes que genera nuestra función mi_uniforme().
# Las funciones estadísticas de R aparecerán al final solamente para comprobar los resultados (principlamente, para realizar los correspondientes test de bonda de ajuste para ver si hemos generado correctamente las variables que nos interesan)

# GENERADOR PSEUDOALEATORIO CONGRUENCIAL MULTIPLICATIVO DE LEHMER

# Es la base para poder generar los números pseudoaleatorios que nos permiten generar el resto de variables

# Recordemos la fórmula (usaremos los parámetros estándar que sabemos que dan un ciclo muy largo y tiene buenas propiedades):

# X_(n+1) = (16807 * X_n) mod (2^31 - 1).

semilla <- 2026

mi_uniforme <- function(n = 1){
  
  u <- numeric(n)
  
  for(i in seq_len(n)){
    
    semilla <<- (7^5 * semilla) %% (2^31-1) # Esto lo que permite es que se actualiza el valor fuera de las función
    
    u[i] <- semilla / (2^31-1)
  }
  
  return(u)
}

# Vamos con las distintas funciones de generación:

# UNIFORME DISCRETA ENTRE LOS ENTEROS a Y b 

# Para ello usamos el método de inversión que vimos en la hoja de ejercicios:

# a + floor((b-a+1)*U).

# Primero debemos asegurarnos que los extremos son enteros y además que los límites son válidos
mi_uniforme_discreta <- function(a, b){
  if(a > b || a != floor(a) || b != floor(b)){stop("Limites invalidos")}
  a + floor((b - a + 1) * mi_uniforme(1))
}

# VARIABLE DISCRETA CON PROBABILIDADES DIFERENTES

# Para este tipo de variables usaremos el método general de inversión discreta: dividimos (0,1) en intervalos cuyas longitudes son las probabilidades, y vemos en cuál cae nuestra uniforme. Usaremos esta función para generar el número de miembros y habitaciones.

# Ejemplo de uso: mi_discreta(c(1,2,3), c(0.2,0.5,0.3))

# Primero debemos comprobar que el número de valores y probabilidades sean igual, que la longitud no sea 0 y que todas las probabilidades sean mayores que 0 y sumen 1

mi_discreta <- function(valores, probabilidades){
  if(length(valores) != length(probabilidades) || length(valores) == 0 ||
     any(probabilidades < 0) || abs(sum(probabilidades) - 1) > 1e-8){
    stop("Error en la llamada de la función de generación de una variable discreta")
  }
  u <- mi_uniforme()
  valores[which(u < cumsum(probabilidades))[1]]
}

# BERNOULLI POR COMPARACIÓN CON UNA UNIFORME:

# Si U < p devolvemos 1 y en otro caso devolvemos 0. Esta misma idea sirve para decidir si un trámite fracasa, si una familia desiste o si busca de manera informada o no

mi_bernoulli <- function(p){
  if(p < 0 || p > 1){stop("p debe estar entre 0 y 1")}
  as.integer(mi_uniforme() < p)
}

# POISSON POR INVERSIÓN DE SU FUNCIÓN DE DISTRIBUCIÓN:

# Para la Poisson, usamos el método de transformada inversa. Se acumulan P(X=0), P(X=1), ... hasta superar una uniforme.
mi_poisson_inversion <- function(lambda){
  if(lambda < 0){stop("lambda debe ser no negativa")}
  if(lambda == 0){return(0)}
  u <- mi_uniforme()
  x <- 0
  prob <- exp(-lambda)
  acumulada <- prob
  while(u >= acumulada){
    x <- x + 1
    prob <- prob * lambda / x
    acumulada <- acumulada + prob
  }
  x
}

# POISSON POR INVERSIÓN A PARTIR DE UNA UNIFORME:

# En lugar de generar una uniforme dentro de la función, ahora la recibimos
# como argumento. Esto nos permitirá utilizar la misma uniforme en distintas
# políticas y comparar los resultados bajo las mismas llegadas aleatorias.

mi_poisson_u <- function(u, lambda){
  
  x <- 0
  prob <- exp(-lambda)
  acumulada <- prob
  
  while(u >= acumulada){
    
    x <- x + 1
    prob <- prob * lambda/x
    acumulada <- acumulada + prob
  }
  
  return(x)
}

# UNIFORME CONTINUA EN (a,b)

# Usamos, de nuevo, transformada inversa:

mi_uniforme_intervalo <- function(a,b){
  a + (b-a) * mi_uniforme()
}

# EXPONENCIAL DE TASA lambda

# Volvemos a usar transformada inversa:

mi_exponencial <- function(lambda){
  if(lambda <= 0){stop("lambda debe ser positiva")}
  -log(mi_uniforme()) / lambda
}

# GENERACIÓN DE NORMALES:

# Recordemos que lo interesante es generar una N(0,1) y luego reescalar correctamente.

# GENERACIÓN DE NORMALES ESTÁNDARES POR BOX-MULLER:

# Recordemos que este método transforma dos uniformes independientes en dos normales estándar independientes. Como obtenemos dos valores por cada pareja de uniformes, vamos a aprovechar ambos para generar n normales sin desperdiciar ninguno.

mis_normales_box <- function(n){
  
  normales <- numeric(n)
  
  for(i in seq_len(ceiling(n / 2))){ # Importante, porque vamos de 2 en 2
    
    # Generamos las dos uniformes necesarias para aplicar Box-Muller.
    
    u1 <- mi_uniforme()
    u2 <- mi_uniforme()
    
    # Calculamos las dos normales estándar que nos proporciona el método.
    
    z1 <- sqrt(-2 * log(u1)) * cos(2 * pi * u2)
    z2 <- sqrt(-2 * log(u1)) * sin(2 * pi * u2)
    
    # Guardamos la primera normal en la posición impar correspondiente.
    
    normales[2*i - 1] <- z1
    
    # Solo guardamos la segunda si todavía necesitamos más valores. Esto es importante cuando n es impar (porque no debemos de usar la última. se podría optimizar al máximo si ese valor que sobrase lo guardásemos para luego, pero con la optimización que hemos hecho estamos satisfechos).
    
    if(2*i <= n){
      normales[2*i] <- z2
    }
  }
  
  normales
}

# NORMAL APROXIMADA POR EL TEOREMA CENTRAL DEL LIMITE

# Este método lo programamos pero NO lo vamos a usar (es muy ineficiente, pues observamos que para generar un solo valor de la normal necesitamos 12 valores de la uniforme. En el método de Box-Muller vimos que con dos uniformes obteníamos dos valores de la normal, mucho más eficiente en el sentido expresado).

mi_normal_tcl <- function(){
  sum(mi_uniforme(12)) - 6
}

# NORMAL ESTANDAR POR ACEPTACION-RECHAZO CON EXPONENCIAL(1)

# Vimos en la hoja de problemas 3 que podemos generar una normal mediante aceptación rechazo usando la exponencial para ello (primero nos restringimos a los valores positivos y, aprovechándonos de que la normal es una función simétrica, sorteamos con igual probabilidad el signo)
mi_normal_rechazo <- function(){
  repeat{
    y <- mi_exponencial(1)
    if(mi_uniforme() <= exp(-(y-1)^2/2)){break}
  }
  signo <- ifelse(mi_bernoulli(0.5) == 1, 1, -1)
  signo*y
}

# NORMAL CON MEDIA mu Y DESVIACION TIPICA sigma.

mi_normal <- function(n, mu = 0, sigma = 1, metodo = "box"){
  
  if(metodo == "box"){
    
    z <- mis_normales_box(n)
    
  } else if(metodo == "rechazo"){
    
    z <- replicate(n, mi_normal_rechazo())
    
  } else {
    
    stop("Método no válido")
  }
  
  mu + sigma * z
}

# LOGNORMAL POR CAMBIO DE VARIABLE: X=exp(Y), Y NORMAL.
mi_lognormal <- function(n, meanlog, sdlog){
  
  exp(mi_normal(n, meanlog, sdlog))
}

# GAMMA/ERLANG CON FORMA ENTERA POR SUMA DE EXPONENCIALES

# Si el parámetro de forma es entero, tenemos una Erlang, y sabemos que una Erlang es una suma de exponenciales, por lo que bastará generar esas exponenciales.

mi_gamma_suma <- function(shape,scale){
  if(shape < 1 || shape != floor(shape) || scale <= 0){stop("shape entero positivo y scale positiva")}
  sum(replicate(shape, mi_exponencial(1/scale)))
}

# NÚMEROS ANTITÉTICOS:

# Como estudiamos en clase, uno de los métodos de reducción de varianza cuando queremos estudiar el rendimiento de una técnica o solución aplicada a nuestra simulación, podemos generar números antitéticos que permiten la reducción de la varianza. Esto nos será muy útil para la última versión donde comparemos las distintas políticas que se podrían aplicar al mercado inmobiliario.

mi_par_antitetico_exponencial <- function(lambda){
  u <- mi_uniforme()
  c(-log(u)/lambda, -log(1-u)/lambda)
}

# PRUEBAS ESTADÍSTICAS DE LOS GENERADORES:

# Vamos a comprobar si las observaciones simuladas son compatibles con sus distribuciones teóricas. Utilizaremos el test de Kolmogorov-Smirnov (KS) para medir la bondad del ajuste. Recordemos cómo funcionaba este contraste de hipótesis: la hipótesis nula es que los valores siguen la distribución que indicamos.

# Para variables continuas podemos usar ks.test directamente, comparando la muestra con su función de distribución teórica

N <- 1000

prueba_ks <- function(nombre, datos, distribucion){
  
  resultado <- ks.test(datos, distribucion)
  
  cat(nombre, ": KS =", round(as.numeric(resultado$statistic), 4),
      "p-valor =", round(resultado$p.value, 4), "\n")
}

# PRUEBAS DEL GENERADOR PSEUDOALEATORIO DE LEHMER:

# Antes de comprobar las demás distribuciones, vamos a estudiar los números pseudoaleatorios que utilizaremos para generarlas. Primero comprobaremos mediante KS si se ajustan a una uniforme entre 0 y 1.

semilla <- 2026

u <- mi_uniforme(N)

prueba_ks("Uniforme de Lehmer", u, "punif")

# Observamos que el p_valor es mayor que 0.05, así que no tenemos evidencia para rechazar la hipótesis nula. Por tanto, nuestros valores parecen seguir una distribución uniforme entre 0 y 1.

# TEST DE RACHAS PARA ESTUDIAR LA ALEATORIEDAD:

# Del mismo modo, como estudiamos en clase, deberíamos comprobar que se cumple también la hipótesis de aleatoriedad, por lo que aplicaremos el test de rechas.

prueba_rachas <- function(datos){
  
  signos <- datos >= 0.5
  
  n1 <- sum(signos)
  n2 <- sum(!signos)
  n <- length(datos)
  
  # Contamos una racha inicial y añadimos una cada vez que cambia el grupo.
  
  rachas <- 1 + sum(signos[-1] != signos[-n])
  
  # Ahora realizamos la tipificación. Guardamos en variables partes del numerador y denominador para favorecer
  # la facilidad de lectura del código.
  
  num <- 1 + 2*n1*n2/n
  den <- 2*n1*n2*(2*n1*n2-n)/(n^2*(n-1))
  
  # Tipificamos el número de rachas y calculamos el p-valor correspondiente
  
  z <- (rachas - num)/sqrt(den)
  p <- 2*pnorm(-abs(z))
  
  cat("Test de rachas: R =", rachas,
      " Z =", round(z, 4),
      " p-valor =", round(p, 4), "\n")
}

prueba_rachas(u)

cat("\nPRUEBAS DE VARIABLES DISCRETAS\n")

# Para comprobar las variables discretas utilizaremos el test de bondad de ajuste chi-cuadrado. Comparamos cuántas veces aparece cada valor con las frecuencias que esperaríamos obtener según la distribución teórica.

prueba_chi <- function(nombre, datos, valores, probabilidades){
  
  # Calculamos las frecuencias observadas de cada valor posible.
  
  observadas <- sapply(valores, function(x) sum(datos == x))
  
  # Calculamos las frecuencias esperadas multiplicando las probabilidades
  # teóricas por el número de observaciones.
  
  esperadas <- length(datos) * probabilidades
  
  # Realizamos el contraste y mostramos el estadístico y el p-valor.
  
  resultado <- chisq.test(x = observadas, p = probabilidades)
  
  cat(nombre, ": Chi-cuadrado =", round(as.numeric(resultado$statistic), 4),
      "p-valor =", round(resultado$p.value, 4), "\n")
}


# Comprobamos la uniforme discreta entre 1 y 5. Cada valor debe aparecer con probabilidad 1/5.

prueba_chi(
  "Uniforme discreta",
  replicate(N, mi_uniforme_discreta(1, 5)),
  1:5,
  rep(1/5, 5)
)

# Comprobamos la discreta general con las probabilidades que hemos utilizado para generar sus valores.

prueba_chi(
  "Discreta general",
  replicate(N, mi_discreta(1:3, c(0.2, 0.5, 0.3))),
  1:3,
  c(0.2, 0.5, 0.3)
)

# Comprobamos la Bernoulli de parámetro 0.3, que toma el valor 0 con probabilidad 0.7 y el valor 1 con probabilidad 0.3.

prueba_chi(
  "Bernoulli",
  replicate(N, mi_bernoulli(0.3)),
  c(0, 1),
  c(0.7, 0.3)
)

# Comprobamos una Poisson de parámetro 2. Como tiene infinitos valores posibles, agrupamos los valores mayores o iguales que 6 en una última categoría para poder realizar el contraste.

datos <- replicate(N, mi_poisson_inversion(2))

prueba_chi(
  "Poisson",
  pmin(datos, 6),
  0:6,
  c(dpois(0:5, 2), 1 - ppois(5, 2))
)


cat("\nPRUEBAS DE VARIABLES CONTINUAS\n")

prueba_ks(
  "Exponencial",
  replicate(N, mi_exponencial(2)),
  function(x) pexp(x, 2)
)

prueba_ks(
  "Normal Box-Muller",
  mis_normales_box(N),
  "pnorm"
)

prueba_ks(
  "Normal aceptación-rechazo",
  replicate(N, mi_normal_rechazo()),
  "pnorm"
)

prueba_ks(
  "Normal general",
  mi_normal(N, 5, 2),
  function(x) pnorm(x, 5, 2)
)

prueba_ks(
  "Lognormal",
  mi_lognormal(N, log(38000), 0.35),
  function(x) plnorm(x, log(38000), 0.35)
)

prueba_ks(
  "Gamma por suma",
  replicate(N, mi_gamma_suma(2, 15000)),
  function(x) pgamma(x, shape = 2, scale = 15000)
)

# Comprobamos también la Gamma que utilizaremos cuando necesitemos una distribución con parámetro de forma 6, como en versiones anteriores.

prueba_ks(
  "Gamma(6, 30000)",
  replicate(N, mi_gamma_suma(6, 30000)),
  function(x) pgamma(x, shape = 6, scale = 30000)
)

# GRÁFICAS PARA EL INFORME:

# Finalmente vamos a representar dos distribuciones que hemos programado. En ambos casos las compararemos con sus valores teóricos para comprobar visualmente si las observaciones que generamos se ajustan a lo esperado.

# Hemos decidido representar las normales obtenidas por Box-Muller y la Poisson

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# Representamos una muestra de normales obtenidas con Box-Muller y dibujamos encima la función de densidad de la normal estándar.

normales_grafica <- mis_normales_box(N)

pdf("outputs/figures/generadores_normal.pdf", width = 8, height = 5)
hist(normales_grafica, probability = TRUE, breaks = 25,
     col = "#A9CADC", border = "white",
     xlab = "Valor generado", ylab = "Densidad",
     main = "Normal por Box-Muller")
curve(dnorm(x), add = TRUE, col = "#CB6675", lwd = 2.5)
legend("topright", legend = "Densidad teórica N(0,1)",
       col = "#CB6675", lty = 1, lwd = 2.5, bty = "n")
dev.off()

# Para la Poisson comparamos las frecuencias de una muestra con las que esperaríamos teóricamente. Agrupamos los valores mayores o iguales que 6.

poisson_grafica <- replicate(N, mi_poisson_inversion(2))
valores_poisson <- 0:6
frecuencias_observadas <- sapply(valores_poisson, function(x){
  if(x == 6) sum(poisson_grafica >= 6) else sum(poisson_grafica == x)
}) / N
frecuencias_teoricas <- c(dpois(0:5, 2), 1 - ppois(5, 2))

pdf("outputs/figures/generadores_poisson.pdf", width = 8, height = 5)
barplot(rbind(frecuencias_observadas, frecuencias_teoricas), beside = TRUE,
        names.arg = c("0", "1", "2", "3", "4", "5", "6 o más"),
        col = c("#286DA8", "#E1A34B"), border = NA,
        xlab = "Número de llegadas", ylab = "Frecuencia relativa",
        main = "Poisson(2): valores observados y teóricos")
legend("topright", legend = c("Observada", "Teórica"),
       fill = c("#286DA8", "#E1A34B"), bty = "n")
dev.off()
