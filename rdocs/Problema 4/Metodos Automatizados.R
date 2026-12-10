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


#*** Verificando Distribuições ***#

f1 <- fitDist(rent, type="realplus")
f1$fits


fit <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = rent ~area + yearc + location + cheating,   
  family = NO(mu.link = "log"),
  data = rent99
)
summary(fit) 
wp(fit)
plot(fit)

a <- chooseDist(fit, type="realplus")
getOrder(a) 


