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

#------------------------------------------------------------------------------#---- 
#                             Modelo Normal                                    #
#------------------------------------------------------------------------------#----
#*************************** Métodos automatizados ****************************#----
# Modelo nulo (apenas o intercepto)
modelo_nulo <- glm(rent ~ 1,
                   family = gaussian(link = "log"))

modelo_completo <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                       family = gaussian(link = "log"))

stepAIC(modelo_completo,
        direction = "backward")

stepAIC(modelo_nulo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "forward")

# rent ~ area + yearc + cheating + location + kitchen + bath

stepAIC(modelo_completo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "both")
# rent ~ area + yearc + location + bath + kitchen + cheating

#------------------------------------------------------------------------------#----

#------------------------------------------------------------------------------#---- 
#                       Modelo Normal  - Log                                   #
#------------------------------------------------------------------------------#----

fit1_NL <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
               family = gaussian(link = "log"));summary(fit1_NL)


envelope(fit1_NL, rep = 100, conf = 0.95, type = "quantile", cex = 0.5)

fit.model <- fit1_NL
source(here::here("rdocs/Pacotes", "diag_norm_mlg.R"))

# 2755 3015
# 2680 2885
# 426  428 2680
# 426  428 2680
# 350 426

summary(fit1_NL)

fit1_NL_350 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(350));summary(fit1_NL_350)

fit1_NL_426 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(426));summary(fit1_NL_426)

fit1_NL_428 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(428));summary(fit1_NL_428)

fit1_NL_2680 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(2680));summary(fit1_NL_2680)

fit1_NL_2755 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(2755));summary(fit1_NL_2755)

fit1_NL_2885 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(2885));summary(fit1_NL_2885)

fit1_NL_3015 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(3015));summary(fit1_NL_3015)

fit1_NL_w <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(350, 426, 428, 2680, 2755 ,2885, 3015));summary(fit1_NL_w)

#***mudança nas estimativas***#
MR(coef(fit1_NL), coef(fit1_NL_350)) 
MR(coef(fit1_NL), coef(fit1_NL_426))
MR(coef(fit1_NL), coef(fit1_NL_428)) 
MR(coef(fit1_NL), coef(fit1_NL_2680))
MR(coef(fit1_NL), coef(fit1_NL_2755))
MR(coef(fit1_NL), coef(fit1_NL_2885))
MR(coef(fit1_NL), coef(fit1_NL_3015))
MR(coef(fit1_NL), coef(fit1_NL_w))

