# gitbash: cd "/t/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret"
# i hver af de færdige amapper kører vi så eg cat *.csv > 19791.txt
# for at samle dem.

# hvilke er færdige?

library(readr)
library(dplyr)
library(stringr)
library(tidyverse)
library(furrr)

# Denne del skal ikke køres igen - filerne er samlet
# # denne kommand til shell, vil skifte til mappen 19541, og kopiere alle csv filer til textfilen 19541.txt
# # shell("T: && cd KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/19541/ && copy *.csv 19541.txt")
# 
# # Alle mapper i det katalog:
# mapper <- list.files(basePath, full.names = T)
# 
# # dem transmuter vi stille og roligt til de text strenge der skal kastes efter shell.  
# mapper %>% as_tibble() %>% 
#   mutate(folder = str_extract(value, "\\d{5}")) %>% 
#   mutate(value = str_sub(value, 4)) %>% 
#  transmute(kode = str_c("T: && cd ", value, " && copy *.csv ", folder, ".txt")) %>% 
#   pull(kode) %>% 
#   map(shell)
# 
# data <- read_csv2("T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/19531/19531.txt", progress = show_progress(),
#                   locale(encoding = "ISO-8859-1"), col_names = T, col_types = NULL)
# 
# 
# Nu skal vi så have indlæst en af filerne - og have styr på hvad der skal ske af data rensning.
# Der er udfordringer med at jeg har samlet mange! csv filer, der hver i sær havde overskrifter. Og for at gøre det hurtigt
# er her enkelt sæt overskrifter kommet med.
# Det skal der ryddes op i, og kolonne-typer skal ændres tilsvarende. Der er vist også en 
# variabel der er overflødig og kan fjernes. 
# Det gør vi for dem alle, og gemmer i en ny csv fil - der faktisk er en csv fil, for
# pt er de gemt som txt-filer.
# Vi starter med at flytte alle vores txt filer til en separat mappe. 
# 
# Det burde man jo kunne have automatiseret... Det lykkedes mig ikke.
# Filerne omdøbes til csv

# Vi skal nu have indlæst hver af filerne:

filer <-   list.files(path="T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/samlet/", full.names=T)

# Hver af disse filer skal vi så have gjort noget ved.
# I første omgang prøver vi ikke at trække datoer ud, men nøjes med at generere
# csv-filer, der har kolonnerne:
# 
# spalte-nummer
# textblok-nummer
# Top-margen - det er identisk for alle på samme side.
# indholdet af textblokken
# 
# Vi starter med at udvikle det for en enkelt samling - den mindste vi har.
# read_csv2 stiller krav til hvordan filerne slutter - og det er et problem
# read.csv2 løser problemet




temp <- filer[str_detect(filer, "19671")] %>% 
  read.csv2() %>% 
  rename(ID = X) %>% 
  filter(!is.na(ID)) %>%  # da vi samlede filerne, fik vi gentagne overskrifter med
  mutate(across(c(TextBlock,            # numerisk indhold coerces til 
                  linie,                # numerisk
                  år_samling, 
                  spalte), as.numeric)) %>% 
  filter(område != "BottomMargin") %>%  # Lars var ikke interesseret i bundmargen
  arrange(år_samling, spalte, TextBlock, linie, ID) %>%
  filter(!is.na(STYLEREFS)) %>%  # hvor stylerefs er tom, er det fordi det er en 
                                 # bindestreg der er indsat ved orddeling.
  # vi fjerner hyppart2. Men skal have denne for på for at få alt med.
  filter(!(SUBS_TYPE == "HypPart2") | is.na(SUBS_TYPE)) %>%     
  #Hvis subs_content er na, er content lig content:
  mutate(CONTENT = if_else(is.na(SUBS_CONTENT), CONTENT, SUBS_CONTENT)) %>%  
  # Så grupperer vi:
  group_by(spalte, TextBlock, område)  %>% 
  # og samler indholdet:
  summarise(indhold = paste0(CONTENT, collapse=" ")) %>% 
  # og husker at slutte af med ungroup:
  ungroup()
  
topmarginer <- temp %>% 
  filter(område == "TopMargin") %>% 
  rename(TopMargin = indhold) %>% 
  select(-område) %>% 
  group_by(spalte) %>% 
  summarise(TopMargin = paste0(TopMargin, collapse="\\n"))

view(topmarginer)

indhold <- temp %>% 
  filter(område != "TopMargin") %>% 
  select(-område)

filnavn <- "test"

test <- indhold %>% left_join(topmarginer, by="spalte") %>% 
  rename(TextBlock = TextBlock.x) %>% 
  select(-TextBlock.y) %>% 
  relocate(TopMargin, .after = TextBlock) %>% 
  write.csv2(file=paste0("T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/til_lars/",
                                    filnavn,
                                    ".csv", collapse=""))
write.csv2(test, "T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/til_lars/test.csv")

paste0("T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/til_lars/",
       filnavn,
       ".csv", collapse="")

fil <- filer[1]
reformatter <- function(fil){
  filnavn <- str_extract(fil, "\\d{5}")
  år <- str_extract(filnavn, "\\d{4}")
  
  samling <- str_extract(filnavn, "\\d$")
  tic <- Sys.time()
  temp <- read.csv2(fil)   %>% 
    rename(ID = X) %>% 
    filter(!is.na(ID)) %>%  # da vi samlede filerne, fik vi gentagne overskrifter med
    mutate(across(c(TextBlock,            # numerisk indhold coerces til 
                    linie,                # numerisk
                    år_samling, 
                    spalte), as.numeric)) %>% 
    filter(område != "BottomMargin") %>%  # Lars var ikke interesseret i bundmargen
    arrange(år_samling, spalte, TextBlock, linie, ID) %>%
    filter(!is.na(STYLEREFS)) %>%  # hvor stylerefs er tom, er det fordi det er en 
    # bindestreg der er indsat ved orddeling.
    # vi fjerner hyppart2. Men skal have denne for på for at få alt med.
    filter(!(SUBS_TYPE == "HypPart2") | is.na(SUBS_TYPE)) %>%     
    #Hvis subs_content er na, er content lig content:
    mutate(CONTENT = if_else(is.na(SUBS_CONTENT), CONTENT, SUBS_CONTENT)) %>%  
    # Så grupperer vi:
    group_by(spalte, TextBlock, område)  %>% 
    # og samler indholdet:
    summarise(indhold = paste0(CONTENT, collapse=" ")) %>% 
    # og husker at slutte af med ungroup:
    ungroup()
    # Så skal vi have TopMargin og PrintSpace ud i deres egne kolonner:
    
  
  topmarginer <- temp %>% 
    filter(område == "TopMargin") %>% 
    rename(TopMargin = indhold) %>% 
    select(-område) %>% 
    group_by(spalte) %>% 
    summarise(TopMargin = paste0(TopMargin, collapse="\\n"))
  
  indhold <- temp %>% 
    filter(område != "TopMaring") %>% 
    select(-område)
  
  indhold %>% left_join(topmarginer, by="spalte") %>% 
    relocate(TopMargin, .after = TextBlock) %>% 
    mutate(år = år,
            samling = samling) %>% 
    write.csv2(file=paste0("T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/til_lars2/",
                           filnavn,
                           ".csv", collapse=""
    ))
  toc <- Sys.time()
  tibble(fil = filnavn, start = tic, slut =toc)
}



## HUSK - ret hvor filerne skrives til!

filer <-   list.files(path="T:/KUB datalab/Data/Må anvendes til egne workshop/Rå data/FT_ekstraheret/samlet/", full.names=T)



plan(multisession, workers = 7)
tic <- Sys.time()
resultat <- future_map_dfr(filer, reformatter, .progress=T, .options = furrr_options(scheduling = Inf))
toc <- Sys.time()
toc-tic
plan(sequential)

