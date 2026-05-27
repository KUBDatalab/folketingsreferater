# Efter vi har kørt trin 1 - der genererer en dataframe fil_df, med de filer vi skal igennem,
# og laver filstrukturen - som den får fra parametre.R

load("fil_dataframe.rda")

# loader vi parametre.R - der pt primært holder styr på hvor de ekstraherede filer skal gemmes.
source("parametre.R", encoding = "utf8")

# Så loader vi ekstraher_funktion.R, der indeholder ekstraher(), som tager en sti til en fil, og ekstaherer data til en dataframe
source("ekstraher_funktionen.R", encoding = "utf8")

# så loder vi "skriv_csv_til_fil.R", der indeholder funktionen "skriv_csv_til_fil.R", der tager mod en dataframe, gemmer den til
# csv det rigtige sted i mappestrukturen.
# Og noterer i fil_df at den relevante linie i filen er behandlet, og at vi ikke behøver at gøre mere ved den.

source("skriv_csv_til_fil.R", encoding="utf8")

# Nu skriver vi så en samlet funktion, der kombinerer ekstraher med skriv_csv_til_fil
samlet_funktion <- function(x){
  x %>% ekstraher() %>% skriv_csv_til_fil()
}

library(scales)  
library(RColorBrewer)

# Og nu kører vi så.19581F2
# Indlæs seneste udgave af fil_df
# Filtrer de filer fra der ikke er behandlet (de har NA i OK kolonnen)
# Udvælg så mange af dem som du tør køre med, træk stien ud, og map samlet_funktion på dem
# Gem herefter fil_df igen.

#  filter(str_detect(år_samling, "19921")) %>%
#  filter(str_detect(fil, "19581F29")) %>% 


load("fil_dataframe.rda")
frem <- 1
fil_df %>% 
#  filter(!OK) %>%
#  filter(str_detect(år_samling, "19812")) %>%
  filter(fil == "19711F1871_1872.xml") %>% 
  #sample_n(500) %>% 
  pull(sti) %>% 
  map(samlet_funktion)



save(fil_df, file = "fil_dataframe.rda")

