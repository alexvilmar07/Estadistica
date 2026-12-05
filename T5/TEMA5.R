
###########################################################
# 1. ENUNCIADO: "ENCUENTRA EL ESPACIO MUESTRAL"
#              "DETERMINA EL NUMERO DE ELEMENTOS"
############################################################

# Numero de monedas que se lanzan:
n_monedas <- CAMBIAR

# Generar el espacio muestral de lanzamientos de monedas:
argumentos <- rep(list(c("Cara", "Cruz")), n_monedas)
names(argumentos) <- paste0("Moneda", seq_len(n_monedas))
espacio_muestral <- do.call(expand.grid, argumentos)

# Mostrar el espacio muestral:
espacio_muestral

# Numero de elementos del espacio muestral:
nrow(espacio_muestral)


############################################################
# 2. ENUNCIADO: "DETERMINA LA DISTRIBUCION DE PROBABILIDAD
#              DE X = NUMERO DE CARAS"
############################################################

# Contar el numero de caras en cada resultado:
X <- rowSums(espacio_muestral == "Cara")

# Valores posibles de X:
valores_X <- 0:n_monedas

# Probabilidad de cada valor de X:
frecuencias <- table(factor(X, levels = valores_X))
probabilidades <- as.numeric(frecuencias) / nrow(espacio_muestral)

# Tabla de distribucion:
data.frame(
  X = valores_X,
  Probabilidad = probabilidades,
  Acumulada = cumsum(probabilidades)
)


############################################################
# 3. ENUNCIADO: "CALCULA LA ESPERANZA MATEMATICA"
#               "CALCULA E(X)"
############################################################

# Introducir valores posibles y sus probabilidades:
valores <- c(CAMBIAR)
probabilidades <- c(CAMBIAR)

# Esperanza matematica:
sum(valores * probabilidades)


############################################################
# 4. ENUNCIADO: "DADA LA FUNCION DE DISTRIBUCION F(X),
#                CALCULA P(A), P(B) O P(C)"
#
# Introducir:
# valores = puntos donde F(x) tiene saltos.
# F_valores = valor acumulado de F en cada punto de salto.
############################################################

valores <- c(CAMBIAR)
F_valores <- c(CAMBIAR)

# Obtener las probabilidades puntuales a partir de los saltos de F:
probabilidades <- diff(c(0, F_valores))

# P(a < X < b):
a <- CAMBIAR
b <- CAMBIAR
sum(probabilidades[valores > a & valores < b])

# P(a <= X < b):
sum(probabilidades[valores >= a & valores < b])

# P(a <= X <= b):
sum(probabilidades[valores >= a & valores <= b])


############################################################
# 5. ENUNCIADO: "CALCULA LA PROBABILIDAD DE QUE LA CENTRAL
#              ESTE COMPLETAMENTE OCUPADA"
#
# Poisson: X = numero de solicitudes.
# Completamente ocupada si las solicitudes son >= capacidad.
############################################################

# Media de solicitudes por intervalo:
lambda <- CAMBIAR

# Capacidad maxima:
capacidad <- CAMBIAR

# P(X >= capacidad):
1 - ppois(capacidad - 1, lambda = lambda)


############################################################
# FIN DEL FORMULARIO DISCRETO
############################################################