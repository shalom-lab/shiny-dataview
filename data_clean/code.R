library(tidyverse)
library(rio)
library(janitor)

dir('data_clean/dataraw',full.names = T)

df<-import('data_clean/dataraw/2025中科院期刊分区表excel完整版.xlsx') %>%
  clean_names() %>%
  mutate(journal=str_to_sentence(journal)) %>%
  mutate(is_inf=str_detect(str_to_lower(journal),'infectious'),
         is_epi=str_detect(str_to_lower(journal),'epidemiology'),
         is_pub=str_detect(str_to_lower(journal),'public health'),
         top=recode(top,'是'='Y','否'='N'),
         open_access=recode(open_access,'是'='Y','否'='N')) %>%
  rowwise() %>%
  mutate(is_associated = any(c_across(starts_with('is_')))) %>%
  ungroup() %>%
  arrange(is_associated,fen_qu)

export(df,'shiny/data/2025IF_ZKY.csv')

config<-import('shiny/config.json')

rbind(config,data.frame(name='中科院分区2025',data='data/2025IF_ZKY.csv',local=TRUE)) %>%
  unique() %>%
  export('shiny/config.json')


