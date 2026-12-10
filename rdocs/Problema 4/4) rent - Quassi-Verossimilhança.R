source(here::here("rdocs/Pacotes", "Pacotes.R"))

#Dados
data(rent99)

rent99 <- rent99 %>% 
  dplyr::select(rent, 
                area,
                yearc,
                location,
                bath,
                kitchen,
                cheating) %>% 
  dplyr::mutate(yearc = trunc(yearc))

attach(rent99)



#------------------------------------------------------------#
# 1. Variação das funções de variância (todas com ligação log)
#------------------------------------------------------------#

# V(mu) = mu^2 (equivale à Gama com log)
fit1_QVL <- glm(
  rent ~ area + yearc + cheating + location + kitchen + bath,
  family = quasi(link = "log", variance = "mu^2"),
  data = rent99
);summary(fit1_QVL)

summary(fit1_QVL)$dispersion

fit.model <- fit1_QVL
source(here::here("rdocs/Pacotes", "diag_quase.R"))


# V(mu) = mu^3 (equivale à Normal Inversa com log)
fit2_QVL <- glm(
  rent ~ area + yearc + cheating + location + kitchen + bath,
  family = quasi(link = "log", variance = "mu^3"),
  data = rent99
)
summary(fit2_QVL)$dispersion

fit.model <- fit2_QVL
source(here::here("rdocs/Pacotes", "diag_quase.R"))



