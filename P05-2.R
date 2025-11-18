#Juliana Elwenn, Lilli Werwie, Adina Göing
library(readr)
library(dplyr)
library(tidyr)
library(tibble)

#1
patients <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/patients.csv")
measurements <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/measurements1.csv")

#2
#measurements |> pivot_wider(names_from = type,values_from = value) |> 
 # nest(data=c(dated,syst,diast)) |> arrange(pid) -> measurements
measurements |> pivot_wider(names_from = type,values_from = value) |> 
 group_by(pid) |> arrange(pid,dated) |> select(pid,dated,syst,diast) -> measurements
#komische Darstellung an der Seite?

#3
nrow(measurements)-nrow(drop_na(measurements)) #58 Zeilen enthalten NAs
sum(is.na(measurements)) #60 NAs sind insgesamt enthalten
measurements |> replace_na(list(syst=-1,diast=-1)) -> measurements

#4
patients |> select(id,`first name`,`last name`,group,`start of treatment`) |>
  inner_join(measurements,by=c("id"="pid")) |> group_by(id) |> 
  mutate(n_rows_id= n(),diff=max(dated)-min(dated)) |>
  mutate(impl=(as.numeric(diff)+1) - n_rows_id) |> #hier muss +1 gerechnet werden, da wir die Anzahl an gemessenen Tagen wollen und nicht nur die Differenz zwischen den Tagen
  filter(syst == -1 | diast==-1) |>  mutate(expl= n()) |> 
  select(id,`first name`,`last name`,group,impl,expl) |> distinct() -> incompletePatients

#5
incompletePatients |> group_by(group) |> mutate(per_w_miss= n()) |>
  select(group,per_w_miss) |> distinct() -> nMissing

#6
patients |> filter(
  `start of treatment` >= as.Date("2024-07-06") & 
    `start of treatment` <= as.Date("2024-08-15")) |>
  left_join(incompletePatients) |> filter(is.na(impl)) |>
  select(id,`start of treatment`) |> inner_join(measurements, by= c("id"="pid")) |>
  group_by(id) |> mutate(treat= case_when(dated < `start of treatment` ~ "Pre",
                                          dated >= `start of treatment`~ "Post")) |>
  group_by(id,treat) |> summarise(s= mean(syst), d= mean(diast)) |>
  pivot_wider(names_from = treat, values_from = c(s,d)) |>
  select(pid=id, sPre=s_Pre, dPre=d_Pre, sPost=s_Post, dPost=d_Post) -> complpat

#7
complpat |> inner_join(patients |> select(id,group,sex), by=c("pid"="id")) |> 
  mutate(deltasys= abs(sPre-sPost), deltadia= abs(dPre-dPost), deltadist= abs(deltasys-deltadia)) |>
  group_by(group,sex) |> 
    summarise(deltaSysMean= mean(deltasys), deltaDiaMean= mean(deltadia), deltaDistMean=mean(deltadist)) |>
  unite(group,sex,col="group") -> effectSizes
# 5 Spalten?

#8
patients |> filter(
  `start of treatment` >= as.Date("2024-07-06") & 
    `start of treatment` <= as.Date("2024-08-15")) |>
  select(id,`start of treatment`) |> inner_join(measurements, by= c("id"="pid")) |>
  group_by(id) |> mutate(treat= case_when(dated < `start of treatment` ~ "Pre",
                                          dated >= `start of treatment`~ "Post")) |>
  group_by(id,treat) |> summarise(s= mean(syst,na.rm=TRUE), d= mean(diast,na.rm=TRUE)) |>
  pivot_wider(names_from = treat, values_from = c(s,d)) |>
  select(pid=id, sPre=s_Pre, dPre=d_Pre, sPost=s_Post, dPost=d_Post) |>
  inner_join(patients |> select(id,group,sex), by=c("pid"="id")) |> 
  mutate(deltasys= abs(sPre-sPost), deltadia= abs(dPre-dPost), deltadist= abs(deltasys-deltadia)) |>
  group_by(group,sex) |> 
  summarise(deltaSysMean= mean(deltasys), deltaDiaMean= mean(deltadia), deltaDistMean=mean(deltadist)) |>
  unite(group,sex,col="group") -> effectSizesAll
