# ******************** Modelos de Quase-Verossimilhança *****************#


#*********************************** APLICACAO 1 *******************************************#

# Manchas na folha da cevada:

# Os dados referem-se a incidencia de um tipo de mancha observada
# na folha da cevada segundo 10 variedades em 9 locais diferentes. A amostra consiste de 90 
# observacoes em que a resposta é a area afetada da folha (em proporção) e os fatores são a 
# variedade e o local de plantio.


cevada <- scan("cevada.txt", list(prop=0, localP=0, variedade=0))
attach(cevada)

localP <- as.factor(localP); variedade <- as.factor(variedade)

plot(prop~localP, xlab = 'Local de plantio',  ylab = 'Proporção da área afetada')
plot(prop~variedade, xlab = 'Variedade de cevada',  ylab = 'Proporção da área afetada')
hist(prop, ylab = 'Proporção da área afetada')

# Observe que Y é uma proporção contínua - Qual MLG usual seria adequado?

# Ajuste com modelo de quase-verossimilhanca usando V(mu) = mu(1-mu)

fit1 <- glm(prop ~ localP + variedade, 
            family = quasi(link = 'logit', variance = "mu(1-mu)"))
summary(fit1)

fit.model <- fit1
source("diag_quase.txt")  # Existe indicacao de que modelo de quase-verossimilhanca nao se ajustou bem aos dados.

# Como interpreta-se o ajuste?

#------------------------------------------------------------#
X <- model.matrix(fit.model)
n <- nrow(X)
p <- ncol(X)
w <- fit.model$weights
W <- diag(w)
H <- solve(t(X)%*%W%*%X)
H <- sqrt(W)%*%X%*%H%*%t(X)%*%sqrt(W)
h <- diag(H)
sigma2 <- summary(fit.model)$dispersion
ts <- resid(fit.model,type="pearson")/sqrt(sigma2)
di <- (h/((1-h)*2))*(ts^2)
a <- min(ts)
b <- max(ts)


# Gráfico da distância de Cook

plot(di,xlab="Indice", ylab="Distancia de Cook",
     pch=16)
identify(di, n=2) #65 e 38

# Gráfico do Resíduo versus preditor ajustado
plot(predict(fit.model), ts,xlab="Preditor Linear", ylab="Residuo de Pearson",
     ylim=c(a-1,b+1), pch=16)
abline(2,0,lty=2)
abline(-2,0,lty=2)
identify(predict(fit.model), ts, n=3) #24, 65 e 38

#Grafico do residuo versus indices
plot(ts, xlab="Índices", ylab="Residuo de Pearson",
ylim=c(a-1,b+1), pch=16)
abline(2,0,lty=2)
abline(-2,0,lty=2)

#------------------------------------------------------------#


#install.packages("gnm")
require(gnm)

# Ajuste com modelo de quase-verossimilhanca usando V(mu) = mu^2(1-mu)^2

fit2 <-glm(prop ~ localP + variedade, family=wedderburn)
summary(fit2)

fit.model <- fit2
source("diag_quase.txt") 


# Existem observações influentes?


# Ajuste um modelo de regressão linear normal para estes dados. Faça análise de diagnostico.


#*********************************** APLICACAO 2 *******************************************#


# Dados sobre fertilidade feminina em paises

#install.packages("alr4"); 
#?UN11
require(alr4); data(UN11); attach(UN11)

plot(lifeExpF, fertility)
plot(log(ppgdp), fertility)


#Variando formas da funcao V(mu)

fit1 <- glm(fertility~ log(ppgdp)+lifeExpF, family = quasi(link = 'identity',
 variance = "constant"));summary(fit1)

fit.model <- fit1
source("diag_quase.txt") 

fit2 <- glm(fertility~ log(ppgdp)+lifeExpF, family = quasi(link = 'identity',
 variance = "mu"));summary(fit2)

fit.model <- fit2
source("diag_quase.txt") 

fit3 <- glm(fertility~ log(ppgdp)+lifeExpF, family = quasi(link = 'identity',
 variance = "mu^2"));summary(fit3)

fit.model <- fit3
source("diag_quase.txt") 

fit4 <- glm(fertility~ log(ppgdp)+lifeExpF, family = quasi(link = 'identity',
 variance = "mu^3"));summary(fit4)

fit.model <- fit4
source("diag_quase.txt")


# Qual foi o melhor ajuste aos dados?

# Existem observações influentes?

#*********************************** APLICACAO 3 *******************************************#


# Em um experimento para avaliar a atividade viral, as marcas de pústulas foram contadas em várias
# diluições do meio viral.  Utilizou-se o logaritmo na base 2 da diluição como uma covariável, uma
# vez que os níveis de diluição estão em potências crescentes de 2, sugerindo que isso foi considerado
# no planejamento do experimento.

require(GLMsData)
data(pock)
attach(pock)
?pock

plot(Count ~ log2(Dilution))

#Variando formas da funcao V(mu)

fit1 <- glm(Count ~ log2(Dilution), family = quasi(link = 'log', variance = "mu"));summary(fit1)

fit.model <- fit1
source("diag_quase.txt") 


# Ajuste um MLG Poisson e compare com este resultado.

#Retire as observações possivelmente influentes e avalie o impacto no ajuste do modelo.

