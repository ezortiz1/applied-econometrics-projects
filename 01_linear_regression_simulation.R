# ================================
# CONFIGURACIÓN INICIAL
# ================================
set.seed(123)
n <- 1000
obs <- 1:n

# ================================
# MUESTRA 1: UberEats
# ================================

# Variables
x <- rnorm(n, mean = 24, sd = 1.6)                 # Edad
y <- 1200 + 90*x + rnorm(n, mean = 0, sd = 200)    # Salario semanal

# Base de datos
muestra1 <- data.frame(obs, x, y)

# Ver datos
head(muestra1)
summary(muestra1)

# Histogramas
par(mfrow = c(1, 2))

hist(muestra1$x,
     main = "Edad",
     xlab = "",
     ylab = "Frecuencia",
     col = "red")

hist(muestra1$y,
     main = "Salario semanal",
     xlab = "",
     ylab = "Frecuencia",
     col = "blue")

# Diagrama de dispersión + regresión
par(mfrow = c(1, 1))

plot(muestra1$x, muestra1$y,
     xlab = "Edad",
     ylab = "Salario semanal",
     main = "Salario del Repartidor UberEats",
     col = "red")

grid()

modelo1 <- lm(y ~ x, data = muestra1)
abline(modelo1, col = "blue", lwd = 3)


# ================================
# MUESTRA 2: DiDi
# ================================

x2 <- rnorm(n, mean = 22, sd = 4.67)
y2 <- 1800 + 120*x2 + rnorm(n, mean = 0, sd = 250)

muestra2 <- data.frame(obs, x2, y2)

# Histogramas
par(mfrow = c(1, 2))

hist(muestra2$x,
     main = "Edad",
     xlab = "",
     ylab = "Frecuencia",
     col = "red")

hist(muestra2$y,
     main = "Salario semanal",
     xlab = "",
     ylab = "Frecuencia",
     col = "blue")

# Diagrama de dispersión + regresión
par(mfrow = c(1, 1))

plot(muestra2$x, muestra2$y,
     xlab = "Edad",
     ylab = "Salario semanal",
     main = "Salario del Repartidor DiDi",
     col = "black")

grid()

modelo2 <- lm(y2 ~ x2, data = muestra2)
abline(modelo2, col = "orange", lwd = 3)


# ================================
# COMPARACIÓN GRÁFICA FINAL
# ================================

par(mfrow = c(1, 2))

plot(muestra1$x, muestra1$y,
     xlab = "Edad",
     ylab = "Salario semanal",
     main = "UberEats",
     col = "red")
grid()
abline(modelo1, col = "blue", lwd = 3)

plot(muestra2$x, muestra2$y,
     xlab = "Edad",
     ylab = "Salario semanal",
     main = "DiDi",
     col = "black")
grid()
abline(modelo2, col = "orange", lwd = 3)

