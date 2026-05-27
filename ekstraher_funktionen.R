# Her definerer vi funktionen der ekstraherer en given xml-fil til en dataframe
library(xml2)
library(tidyverse)

# Hjælpefunktion til ekstrationen:
ef_3 <- function(x){
  as_tibble(as.list(xml_attrs(x)))
}

# funktionen der tager en fil, og ekstraherer det ønskede data til en dataframe
ekstraher <- function(filnavn){
  print(filnavn)
  read_xml(filnavn) %>%
    xml_root() %>%
    xml_child("d1:Layout") %>%
    xml_child("d1:Page") %>%
    xml_children() %>%
    map(xml_children) %>%
    tibble(område = sapply(lapply(., xml_parent), xml_name),
           nodeset=.
    ) %>%
    rowwise() %>%
    mutate(nodeset = list(nodeset %>% map(xml_children))) %>%
    unnest(nodeset) %>% 
    rownames_to_column(var="TextBlock")  %>% 
    rowwise() %>% 
    mutate(nodeset = list(nodeset %>% map(xml_children))) %>%   
    unnest(nodeset) %>% 
    group_by(TextBlock) %>% 
    mutate(linie = 1:n())  %>% 
    relocate(TextBlock, linie)  %>% 
    rowwise() %>% 
    mutate(nodeset = list(nodeset %>% map(ef_3))) %>% 
    unnest(nodeset) %>% 
    unnest(nodeset) %>% 
    rbind(tribble(~TextBlock, ~linie, ~område, ~CONTENT, ~STYLEREFS, ~SUBS_TYPE, ~SUBS_CONTENT)) %>% 
    select(TextBlock, linie, område, CONTENT, STYLEREFS, SUBS_TYPE, SUBS_CONTENT) %>% 
    drop_na(CONTENT) %>% 
    mutate(fil = filnavn, .before = 1) %>% 
    mutate(TextBlock = as.numeric(TextBlock)) %>% 
    mutate(filnavn = basename(fil)) %>% 
    separate(filnavn, into=c("år_samling", "rest"), "F", remove = F) %>% 
    mutate(rest = str_remove(rest, ".xml")) %>% 
    mutate(spalte = str_remove(rest, "_.*")) %>% 
    select(-rest, -filnavn) %>% 
    mutate(år_samling = as.numeric(år_samling),
           spalte     = as.numeric(spalte)) %>% 
    relocate(spalte, .after = år_samling)
}
