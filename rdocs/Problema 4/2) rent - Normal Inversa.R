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
#                         Modelo Normal Inversa                                #
#------------------------------------------------------------------------------#----
#*************************** Métodos automatizados ****************************#----
# Modelo nulo (apenas o intercepto)
modelo_nulo <- glm(rent ~ 1,
                   family = inverse.gaussian(link = "log"))

modelo_completo <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                       family = inverse.gaussian(link = "log"))

stepAIC(modelo_completo,
        direction = "backward")
# rent ~ area + yearc + location + bath + kitchen + cheating

stepAIC(modelo_nulo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "forward")
# rent ~ area + cheating + yearc + location + kitchen + bath

stepAIC(modelo_completo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "both")
# rent ~ area + yearc + location + bath + kitchen + cheating

#------------------------------------------------------------------------------#---- 
#                         Modelo Normal Inversa  - Log                         #
#------------------------------------------------------------------------------#----

fit1_NIL <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                       family = inverse.gaussian(link = "log"));summary(fit1_NIL)

envelope(fit1_NIL, rep = 100, conf = 0.95, type = "quantile", cex = 0.5)

fit.model <- fit1_NIL
source(here::here("rdocs/Pacotes", "diag_ninv.R"))

#------------------------------------------------------------------------------#---- 
#                         Modelo Normal Inversa  - Log                         #
#------------------------------------------------------------------------------#----

fit1_NII <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                family = inverse.gaussian(link = "identity"));summary(fit1_NII)

envelope(fit1_NII, rep = 100, conf = 0.95, type = "quantile", cex = 0.5)

fit.model <- fit1_NII
source(here::here("rdocs/Pacotes", "diag_ninv.R"))
