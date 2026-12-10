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
#                             Modelo Gama                                    #
#------------------------------------------------------------------------------#----
#*************************** Métodos automatizados ****************************#----
# Modelo nulo (apenas o intercepto)
modelo_nulo <- glm(rent ~ 1,
                   family = Gamma(link = "log"))

modelo_completo <- glm(rent ~ area + yearc + location + cheating + bath  + kitchen ,
                       family = Gamma(link = "log"))

#*** Verificando Covariáveis ***#
stepAIC(modelo_completo,
        direction = "backward")
# rent ~ area + yearc + location + bath + kitchen + cheating
# rent ~ area + yearc + location + bath + kitchen + cheating

stepAIC(modelo_nulo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "forward")
# rent ~ area + yearc + cheating + location + kitchen + bath
# rent ~ area + cheating + yearc + location + kitchen + bath

stepAIC(modelo_completo,
        scope = list(lower = modelo_nulo,
                     upper = modelo_completo),
        direction = "both")
# rent ~ area + yearc + location + bath + kitchen + cheating
# rent ~ area + yearc + location + bath + kitchen + cheating


#------------------------------------------------------------------------------#----
#------------------------------------------------------------------------------#---- 
#                             Modelo Gama  - Log                               #
#------------------------------------------------------------------------------#----

fit1_GL <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                family = Gamma(link = "log")); summary(fit1_GL)

envelope(fit1_GL, rep = 100, conf = 0.95, type = "quantile", cex = 0.5)

fit.model <- fit1_GL
source(here::here("rdocs/Pacotes", "diag_gama.R"))

# 432 2755 3015
# 2592 2885
# 38  428 1658
# 38 426 428
# 426


fit1_GL_w38 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(38));summary(fit1_GL_w38)

fit1_GL_w426 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                   family = gaussian(link = "log"),
                   subset=-c(426));summary(fit1_GL_w426)

fit1_GL_w428 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                    family = gaussian(link = "log"),
                    subset=-c(428));summary(fit1_GL_w428)

fit1_GL_w432 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                    family = gaussian(link = "log"),
                    subset=-c(432));summary(fit1_GL_w432)

fit1_GL_w1658 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                     family = gaussian(link = "log"),
                     subset=-c(1658));summary(fit1_GL_w1658)

fit1_GL_w2592 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                     family = gaussian(link = "log"),
                     subset=-c(2592));summary(fit1_GL_w2592)

fit1_GL_w2755 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                     family = gaussian(link = "log"),
                     subset=-c(2755));summary(fit1_GL_w2755)

fit1_GL_w2885 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                     family = gaussian(link = "log"),
                     subset=-c(2885));summary(fit1_GL_w2885)

fit1_GL_w3015 <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                     family = gaussian(link = "log"),
                     subset=-c(3015));summary(fit1_GL_w3015)


fit1_GL_w <- glm(rent ~ area + yearc + cheating + location + kitchen + bath,
                 family = gaussian(link = "log"),
                 subset=-c(38, 426, 428, 432, 1658, 2592, 2755 ,2885, 3015));summary(fit1_GL_w)

#***mudança nas estimativas***#
MR(coef(fit1_GL), coef(fit1_GL_w38)) 
MR(coef(fit1_GL), coef(fit1_GL_w426))
MR(coef(fit1_GL), coef(fit1_GL_w428))
MR(coef(fit1_GL), coef(fit1_GL_w432))
MR(coef(fit1_GL), coef(fit1_GL_w1658))
MR(coef(fit1_GL), coef(fit1_GL_w2592))
MR(coef(fit1_GL), coef(fit1_GL_w2755))
MR(coef(fit1_GL), coef(fit1_GL_w2885))
MR(coef(fit1_GL), coef(fit1_GL_w3015))
MR(coef(fit1_GL), coef(fit1_GL_w))

#------------------------------------------------------------------------------#---- 
#    Modelo Gama - Identidade  (melhor, menos sensível a retirada de pontos)   #
#------------------------------------------------------------------------------#----

fit1_GI <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
               family = Gamma(link = "identity")); summary(fit1_GI)

envelope(fit1_GI, rep = 100, conf = 0.95, type = "quantile", cex = 0.5)

fit.model <- fit1_GI
source(here::here("rdocs/Pacotes", "diag_gama.R"))
#1    7    8    9 1932
#7    9   27 2592
#27   38  428 1658
#38 426 428
#426

sum(fitted(fit1_GI) <= 0)   # deve ser 0
min(fitted(fit1_GI))        # deve ser > 0 e longe de zero
max(fitted(fit1_GI))

fit1_GI_w1 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                  family = Gamma(link = "identity"),
                  subset=-c(1));summary(fit1_GI_w1)

fit1_GI_w7 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                 family = Gamma(link = "identity"),
                 subset=-c(7));summary(fit1_GI_w7)

fit1_GI_w8 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                  family = Gamma(link = "identity"),
                  subset=-c(8));summary(fit1_GI_w8)

fit1_GI_w9 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                  family = Gamma(link = "identity"),
                  subset=-c(9));summary(fit1_GI_w9)

fit1_GI_w27 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                   family = Gamma(link = "identity"),
                   subset=-c(27));summary(fit1_GI_w27)

fit1_GI_w38 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                   family = Gamma(link = "identity"),
                   subset=-c(38));summary(fit1_GI_w38)

fit1_GI_w426 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                    family = Gamma(link = "identity"),
                    subset=-c(426));summary(fit1_GI_w426)

fit1_GI_w428 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                    family = Gamma(link = "identity"),
                    subset=-c(428));summary(fit1_GI_w428)

fit1_GI_w432 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                    family = Gamma(link = "identity"),
                    subset=-c(432));summary(fit1_GI_w432)

fit1_GI_w1658 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                     family = Gamma(link = "identity"),
                     subset=-c(1658));summary(fit1_GI_w1658)

fit1_GI_w1932 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                     family = Gamma(link = "identity"),
                     subset=-c(1932));summary(fit1_GI_w1932)

fit1_GI_w2592 <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                     family = Gamma(link = "identity"),
                     subset=-c(2592));summary(fit1_GI_w2592)

fit1_GI_w <- glm(rent ~ area + yearc + location +  bath + kitchen + cheating,
                 family = Gamma(link = "identity"),
                 subset=-c(1, 7, 8, 9, 27, 38, 426, 428, 432, 1658, 1932, 2592));summary(fit1_GI_w)

#***mudança nas estimativas***#
MR(coef(fit1_GI), coef(fit1_GI_w1)) 
MR(coef(fit1_GI), coef(fit1_GI_w7)) 
MR(coef(fit1_GI), coef(fit1_GI_w8)) 
MR(coef(fit1_GI), coef(fit1_GI_w9)) 
MR(coef(fit1_GI), coef(fit1_GI_w27))
MR(coef(fit1_GI), coef(fit1_GI_w38)) 
MR(coef(fit1_GI), coef(fit1_GI_w426)) 
MR(coef(fit1_GI), coef(fit1_GI_w428)) 
MR(coef(fit1_GI), coef(fit1_GI_w432)) 
MR(coef(fit1_GI), coef(fit1_GI_w1658)) 
MR(coef(fit1_GI), coef(fit1_GI_w1932)) 
MR(coef(fit1_GI), coef(fit1_GI_w2592)) 
MR(coef(fit1_GI), coef(fit1_GI_w)) 

