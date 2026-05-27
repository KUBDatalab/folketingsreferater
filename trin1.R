# Første skridt.
# Hent listen over filer vi skal arbejde med, og gem den som en dataframe

library(tidyverse)
library(xml2)
source("parametre.R", encoding="utf8")


# Mapperne ligger alle i dette katalog:
basePath <- "T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data"

# Alle mapper i det katalog:
mapper <- list.files(basePath, full.names = T)

# ikke alle mapper indeholder filerne fra folketingstidende:
mapper <- mapper[str_detect(mapper, "Folketingstidende")]

# Så trækker jeg alle undermapper:

undermapper <- map(mapper, list.files, full.names=T)

# map returnerer en liste. Den unlister vi:
undermapper <- undermapper %>% unlist

# vi skal nu yderligere et niveau ned. 

under_undermapper <- map(undermapper, list.files, full.names=T, pattern = "F[1-9][\\d_]*")

# også her leverer map en liste. Den unlister vi:
under_undermapper <- under_undermapper %>% unlist

fil_liste <- map(under_undermapper, list.files, full.names=T)

fil_liste_vektor <- fil_liste %>% unlist

fil_df <- fil_liste_vektor %>% 
  enframe(name = NULL, value="sti") %>% 
  mutate(fil = basename(sti)) %>% 
  separate(fil, into=c("år_samling", "resten"), "F", remove = F) %>%
  select(-resten)

# her omkring skal vi have styr på det med "old"

# Vi tilføjer en kolonne til at holde styr på om en given linie/fil er blevet behandlet og gemt korrekt.
fil_df$OK <- F

# Og så gemmer vi dataframen, så vi kan hive fat i den igen.
save(fil_df, file = "fil_dataframe.rda")



# Denne funktion tester om en given undermappe i en mappe eksisterer. Hvis ikke, opretter vi den:
# ekstraktions_path kommer fra parametre.R
lav_mapper <- function(subdir){
  dir.create(file.path(ekstraktions_path, subdir), showWarnings = F )
}

# Dette er listen over år og samlinger. Vi laver en mappe pr. år/samling i ekstraktions_path
fil_df %>% pull(år_samling) %>% unique %>% map(lav_mapper)


