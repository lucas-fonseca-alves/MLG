#------------------------------------------------------------#
# Para rodar este programa deixe no objeto fit.model a
# saída do ajuste do modelo de quase-verossimilhança.
# Deixe os dados disponíveis através do comando attach(...).
# Depois use o comando source(...) no R para executar o programa.
# A sequência de comandos é a seguinte:
#
#        > fit.model <- ajuste
#        > attach(dados)
#        > source("diag_quase")
#
# A saída terá três gráficos:
#   (1) Distância de Cook (pontos influentes)
#   (2) Resíduo de Pearson vs. preditor linear
#   (3) Resíduo de Pearson vs. índices
#
# Para identificar os pontos que mais se destacam usar o
# comando identify(...). Se por exemplo se destacam três
# pontos no plot(fitted(fit.model), h, ...), após esse
# comando coloque
#
#        > identify(fitted(fit.model), h, n=3)
#
# O mesmo pode ser feito nos demais gráficos. Nos gráficos
# de resíduos foram colocados os limites ylim=c(a-1,b+1),
# em que a é o menor valor e b o maior valor para o resíduo.
#------------------------------------------------------------#

par(mfrow = c(1, 3))

X <- model.matrix(fit.model)
n <- nrow(X)
p <- ncol(X)
w <- fit.model$weights
W <- diag(w)
H <- solve(t(X) %*% W %*% X)
H <- sqrt(W) %*% X %*% H %*% t(X) %*% sqrt(W)
h <- diag(H)
sigma2 <- summary(fit.model)$dispersion
ts <- resid(fit.model, type = "pearson") / sqrt(sigma2)
di <- (h / ((1 - h) * 2)) * (ts^2)
a <- min(ts)
b <- max(ts)

# (1) Gráfico da distância de Cook
plot(di, xlab = "Índice", ylab = "Distância de Cook", pch = 16)
# identify(di, n = 2)

# (2) Gráfico do resíduo vs. preditor linear
plot(predict(fit.model), ts,
     xlab = "Preditor Linear", ylab = "Resíduo de Pearson",
     ylim = c(a - 1, b + 1), pch = 16)
abline(2, 0, lty = 2)
abline(-2, 0, lty = 2)
# identify(predict(fit.model), ts, n = 3)

# (3) Gráfico do resíduo vs. índices
plot(ts, xlab = "Índices", ylab = "Resíduo de Pearson",
     ylim = c(a - 1, b + 1), pch = 16)
abline(2, 0, lty = 2)
abline(-2, 0, lty = 2)
# identify(ts, n = 4)

#------------------------------------------------------------#