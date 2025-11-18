#Juliana Elwenn, Lilli Werwie, Adina Göing
library(readr)
library(stringr)
library(dplyr)
library(tidyr)
library(tibble)
states <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/us_states.csv")
revenues <- read_delim("/Users/adina/Vorlesung R/Programmiersprache R/revenues.csv", delim = ";") # kein Komma als Spaltenbegrenzung benutzt? -> weil in headquartes Kommata vorkommen
cities <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/us_cities.csv")
employers <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/employers.csv")
shootings <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/mass_shootings_2022.csv")
marketCap <- read_csv("/Users/adina/Vorlesung R/Programmiersprache R/companies_mc.csv")

states |> mutate_if(is.character,str_trim) -> states
revenues |> mutate_if(is.character,str_trim) -> revenues
cities |> mutate_if(is.character,str_trim) -> cities
employers |> mutate_if(is.character,str_trim) -> employers
shootings |> mutate_if(is.character,str_trim) -> shootings
marketCap |> mutate_if(is.character,str_trim) -> marketCap

#1
marketCap |> mutate(
  number= market_cap |> str_remove_all("[A-Z]|\\$") |> as.numeric(),
  market_cap= case_when(str_detect(market_cap,"B") ~ number,
                                      str_detect(market_cap,"T") ~ number*1000)) |> select(!number) -> marketCap

#2
revenues |> mutate(
  number= rev_change |> str_remove_all("[A-z]|\\%") |> as.numeric()/100,
  rev_change= case_when(str_detect(rev_change,"In") ~ 1+number,
                        str_detect(rev_change,"De") ~ 1-number)) |> select(!number) -> revenues

#3
revenues |> mutate(
  revenue_2020= revenue_2021*(2-rev_change),
  place_20= row_number(desc(revenue_2020)),
  place_21= row_number(desc(revenue_2021)),
  place_diff= (place_20-place_21)
  ) -> revenues
revenues |> arrange(place_diff) |> slice_tail (n=1) #company: Valero E. hat sich am meisten verbessert
revenues |> arrange(place_diff) |> slice_head (n=1) #stoneX am meisten verschlechtert
revenues |> select(!(starts_with("place"))) -> revenues # soll das entfernt werden?

#4
revenues |> separate(headquarter,sep=", ",into= c("hq_city","hq_state"))  -> revenues

#5
revenues |> select(company,hq_city,hq_state) |> inner_join(
  states |> select(name,capital),by=c("hq_state"="name")
  ) |> mutate(ci_ca=hq_city==capital) |> summarise(sum(ci_ca))

#6
employers |> left_join(
  revenues |> select(company,revenue_2021), by=c("employer"="company")
) |> mutate(rev_per_head= revenue_2021/employees,
            rev_per_head= case_when(is.na(rev_per_head) ~ (min(rev_per_head,na.rm=TRUE)/2),
                                    TRUE ~ rev_per_head)) -> rph
rph |> left_join(
  revenues |> select(company,sector), by=c("employer"="company")
) |> filter(!is.na(revenue_2021)) |> select(sector,mean_per_cap_rev=rev_per_head
                                            ) |> arrange(sector) -> mpcr

#7
cities |> group_by(state) |> mutate(rank=row_number(desc(Estim_2021))) |>
  arrange(Estim_2021) |> slice(1:300) |> select(city,state,rank)|> 
 inner_join(
  states |> select(capital), by=c("city"="capital")
)

#8
shootings |> group_by(State) |> 
  summarize(killed_state=sum(`# Killed`)) |> 
  arrange(desc(killed_state)) |> select(State)
