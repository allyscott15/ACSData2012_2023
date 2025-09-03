library(DBI)
library(odbc)
library(tidycensus)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(data.table)
library(tidyr)
library(stringr)

#census_api_key("05cb29c6eb956196e93c46b3f9861df102c6568b", install = TRUE, overwrite = TRUE)

#This loads in variables you can include that you want to look at.  
vars <- load_variables(datayear, dataset = "acs5")

#Variables you want to look at for each county from ACS
myvars = c(TotPop = "B01003_001", 
           MaleUnder5 = "B01001_003",
           Male5t9 = "B01001_004",
           Male10t14 = "B01001_005",
           Male15t17 = "B01001_006",
           Male18a19 = "B01001_007",
           Male20 = "B01001_008",
           Male21 = "B01001_009",
           Male22t24 = "B01001_010",
           Male25t29 = "B01001_011",
           Male30t34 = "B01001_012",
           Male35t39 = "B01001_013",
           Male40t44 = "B01001_014",
           Male45t49 = "B01001_015",
           Male50t54 = "B01001_016",
           MaleAge55t59 = "B01001_017",
           MaleAge60t61 = "B01001_018",
           MaleAge62t64 = "B01001_019",
           MaleAge65t66 = "B01001_020",
           MaleAge67t69 = "B01001_021",
           MaleAge70t74 = "B01001_022",
           MaleAge75t79 = "B01001_023",
           MaleAge80t84 = "B01001_024",
           MaleAge85Plus = "B01001_025",
           FemaleUnder5 = "B01001_027",
           Female5t9 = "B01001_028",
           Female10t14 = "B01001_029",
           Female15t17 = "B01001_030",
           Female18a19 = "B01001_031",
           Female20 = "B01001_032",
           Female21 = "B01001_033",
           Female22t24 = "B01001_034",
           Female25t29 = "B01001_035",
           Female30t34 = "B01001_036",
           Female35t39 = "B01001_037",
           Female40t44 = "B01001_038",
           Female45t49 = "B01001_039",
           Female50t54 = "B01001_040",
           FemaleAge55t59 = "B01001_041",
           FemaleAge60t61 = "B01001_042",
           FemaleAge62t64 = "B01001_043",
           FemaleAge65t66 = "B01001_044",
           FemaleAge67t69 = "B01001_045",
           FemaleAge70t74 = "B01001_046",
           FemaleAge75t79 = "B01001_047",
           FemaleAge80t84 = "B01001_048",
           FemaleAge85Plus = "B01001_049",
           BlackTotPop = "B01001B_001", 
           B.MaleUnder5 = "B01001B_003",
           B.Male5t9 = "B01001B_004",
           B.Male10t14 = "B01001B_005",
           B.Male15t17 = "B01001B_006",
           B.Male18a19 = "B01001B_007",
           B.Male20t24 = "B01001B_008",
           B.Male25t29 = "B01001B_009",
           B.Male30t34 = "B01001B_010",
           B.Male35t44 = "B01001B_011",
           B.Male45t54 = "B01001B_012",
           B.Male55t64 = "B01001B_013",
           B.Male65t74 = "B01001B_014",
           B.Male75t84 = "B01001B_015",
           B.Male85Plus = "B01001B_016",
           B.FemaleUnder5 = "B01001B_018",
           B.Female5t9 = "B01001B_019",
           B.Female10t14 = "B01001B_020",
           B.Female15t17 = "B01001B_021",
           B.Female18a19 = "B01001B_022",
           B.Female20t24 = "B01001B_023",
           B.Female25t29 = "B01001B_024",
           B.Female30t34 = "B01001B_025",
           B.Female35t44 = "B01001B_026",
           B.Female45t54 = "B01001B_027",
           B.Female55t64 = "B01001B_028",
           B.Female65t74 = "B01001B_029",
           B.Female75t84 = "B01001B_030",
           B.Female85Plus = "B01001B_031",
           HispanicTotPop = "B01001I_001", 
           H.MaleUnder5 = "B01001I_003",
           H.Male5t9 = "B01001I_004",
           H.Male10t14 = "B01001I_005",
           H.Male15t17 = "B01001I_006",
           H.Male18a19 = "B01001I_007",
           H.Male20t24 = "B01001I_008",
           H.Male25t29 = "B01001I_009",
           H.Male30t34 = "B01001I_010",
           H.Male35t44 = "B01001I_011",
           H.Male45t54 = "B01001I_012",
           H.Male55t64 = "B01001I_013",
           H.Male65t74 = "B01001I_014",
           H.Male75t84 = "B01001I_015",
           H.Male85Plus = "B01001I_016",
           H.FemaleUnder5 = "B01001I_018",
           H.Female5t9 = "B01001I_019",
           H.Female10t14 = "B01001I_020",
           H.Female15t17 = "B01001I_021",
           H.Female18a19 = "B01001I_022",
           H.Female20t24 = "B01001I_023",
           H.Female25t29 = "B01001I_024",
           H.Female30t34 = "B01001I_025",
           H.Female35t44 = "B01001I_026",
           H.Female45t54 = "B01001I_027",
           H.Female55t64 = "B01001I_028",
           H.Female65t74 = "B01001I_029",
           H.Female75t84 = "B01001I_030",
           H.Female85Plus = "B01001I_031",
           WhiteTotPop = "B01001H_001", 
           W.MaleUnder5 = "B01001H_003",
           W.Male5t9 = "B01001H_004",
           W.Male10t14 = "B01001H_005",
           W.Male15t17 = "B01001H_006",
           W.Male18a19 = "B01001H_007",
           W.Male20t24 = "B01001H_008",
           W.Male25t29 = "B01001H_009",
           W.Male30t34 = "B01001H_010",
           W.Male35t44 = "B01001H_011",
           W.Male45t54 = "B01001H_012",
           W.Male55t64 = "B01001H_013",
           W.Male65t74 = "B01001H_014",
           W.Male75t84 = "B01001H_015",
           W.Male85Plus = "B01001H_016",
           W.FemaleUnder5 = "B01001H_018",
           W.Female5t9 = "B01001H_019",
           W.Female10t14 = "B01001H_020",
           W.Female15t17 = "B01001H_021",
           W.Female18a19 = "B01001H_022",
           W.Female20t24 = "B01001H_023",
           W.Female25t29 = "B01001H_024",
           W.Female30t34 = "B01001H_025",
           W.Female35t44 = "B01001H_026",
           W.Female45t54 = "B01001H_027",
           W.Female55t64 = "B01001H_028",
           W.Female65t74 = "B01001H_029",
           W.Female75t84 = "B01001H_030",
           W.Female85Plus = "B01001H_031"
)

#Creating a function 
get_census_data <- function(years, states, vars) {
  map_df(years, function(y) {
    get_acs(
      geography = "county",
      variables = vars,
      state = states,
      geometry = FALSE,
      year = y,
      output = "wide",
      survey = "acs5"
    ) %>%
      select(-ends_with("M")) %>%
      mutate(year = y)
  }) %>%
    rename_with(~ gsub("E$", "", .x)) # clean names
}


CensusDataCounties <- get_census_data(
  years = 2012:2023,
  states = c("IN", "KY"),
  vars = myvars
)


#______________Group variables together to get population groups you want_______ 
CountyGroupsPop <- CensusDataCounties %>%
  mutate (
    TotPopUnder65 = (MaleUnder5+Male5t9+Male10t14+Male15t17+Male18a19+Male20+Male21+Male22t24+Male25t29+Male30t34+
                       Male35t39+Male40t44+Male45t49+Male50t54+MaleAge55t59+MaleAge60t61+MaleAge62t64+
                       FemaleUnder5+Female5t9+Female10t14+Female15t17+Female18a19+Female20+Female21+Female22t24+Female25t29+
                       Female30t34+Female35t39+Female40t44+Female45t49+Female50t54+FemaleAge55t59+FemaleAge60t61+FemaleAge62t64),
    TotPop65t74 = (MaleAge65t66+MaleAge67t69+MaleAge70t74+FemaleAge65t66+FemaleAge67t69+FemaleAge70t74),
    
    TotPop75t84 = (MaleAge75t79+MaleAge80t84+FemaleAge75t79+FemaleAge80t84),
    
    TotPop85Plus = (MaleAge85Plus+FemaleAge85Plus), 
    
    BlackPopUn65 = (B.MaleUnder5+B.Male5t9+B.Male10t14+B.Male15t17+B.Male18a19+B.Male20t24+B.Male25t29+B.Male30t34+B.Male35t44+
                      B.Male45t54+B.Male55t64+B.FemaleUnder5+B.Female5t9+B.Female10t14+B.Female15t17+B.Female18a19+B.Female20t24+
                      B.Female25t29+B.Female30t34+B.Female35t44+B.Female45t54+B.Female55t64),
    
    BlackPop65t74 = (B.Male65t74+B.Female65t74), 
    
    BlackPop75t84 = (B.Male75t84+B.Female75t84),
    
    BlackPop85Plus = (B.Male85Plus+B.Female85Plus),
    
    HisPopUn65 = (H.MaleUnder5+H.Male5t9+H.Male10t14+H.Male15t17+H.Male18a19+H.Male20t24+H.Male25t29+H.Male30t34+H.Male35t44+
                    H.Male45t54+H.Male55t64+H.FemaleUnder5+H.Female5t9+H.Female10t14+H.Female15t17+H.Female18a19+H.Female20t24+
                    H.Female25t29+H.Female30t34+H.Female35t44+H.Female45t54+H.Female55t64),
    
    HisPop65t74 = (H.Male65t74+H.Female65t74), 
    
    HisPop75t84 = (H.Male75t84+H.Female75t84),
    
    HisPop85Plus = (H.Male85Plus+H.Female85Plus),
    
    WhitePopUn65 = (W.MaleUnder5+W.Male5t9+W.Male10t14+W.Male15t17+W.Male18a19+W.Male20t24+W.Male25t29+W.Male30t34+W.Male35t44+
                    W.Male45t54+W.Male55t64+W.FemaleUnder5+W.Female5t9+W.Female10t14+W.Female15t17+W.Female18a19+W.Female20t24+
                    W.Female25t29+W.Female30t34+W.Female35t44+W.Female45t54+W.Female55t64),
    
    WhitePop65t74 = (W.Male65t74+W.Female65t74), 
    
    WhitePop75t84 = (W.Male75t84+W.Female75t84),
    
    WhitePop85Plus = (W.Male85Plus+W.Female85Plus),
    
    Geography_Type = 'County',
    
    Year = year,
    
    Geography = NAM
    
  )

#Select which columns you want
CountyGroupsPop <- CountyGroupsPop %>%
  select(Geography_Type, Geography, Year, TotPop, BlackTotPop, HispanicTotPop, WhiteTotPop, TotPopUnder65, HisPopUn65, BlackPopUn65, WhitePopUn65, TotPop65t74, BlackPop65t74,
         HisPop65t74, WhitePop65t74, TotPop75t84, BlackPop75t84, HisPop75t84, WhitePop75t84, TotPop85Plus, BlackPop85Plus, HisPop85Plus, WhitePop85Plus)


##_________DOING THE SAME THING BUT FOR STATE____________________________________

#Creating a function 
get_census_data_st <- function(years, states, vars) {
  map_df(years, function(y) {
    get_acs(
      geography = "state",
      variables = vars,
      state = states,
      geometry = FALSE,
      year = y,
      output = "wide",
      survey = "acs5"
    ) %>%
      select(-ends_with("M")) %>%
      mutate(year = y)
  }) %>%
    rename_with(~ gsub("E$", "", .x)) # clean names
}


CensusDataStates <- get_census_data_st(
  years = 2012:2023,
  states = c("IN", "KY"),
  vars = myvars
)


#______________Group variables together to get population groups you want_______ 
StateGroupsPop <- CensusDataStates %>%
  mutate (
    TotPopUnder65 = (MaleUnder5+Male5t9+Male10t14+Male15t17+Male18a19+Male20+Male21+Male22t24+Male25t29+Male30t34+
                       Male35t39+Male40t44+Male45t49+Male50t54+MaleAge55t59+MaleAge60t61+MaleAge62t64+
                       FemaleUnder5+Female5t9+Female10t14+Female15t17+Female18a19+Female20+Female21+Female22t24+Female25t29+
                       Female30t34+Female35t39+Female40t44+Female45t49+Female50t54+FemaleAge55t59+FemaleAge60t61+FemaleAge62t64),
    TotPop65t74 = (MaleAge65t66+MaleAge67t69+MaleAge70t74+FemaleAge65t66+FemaleAge67t69+FemaleAge70t74),
    
    TotPop75t84 = (MaleAge75t79+MaleAge80t84+FemaleAge75t79+FemaleAge80t84),
    
    TotPop85Plus = (MaleAge85Plus+FemaleAge85Plus), 
    
    BlackPopUn65 = (B.MaleUnder5+B.Male5t9+B.Male10t14+B.Male15t17+B.Male18a19+B.Male20t24+B.Male25t29+B.Male30t34+B.Male35t44+
                      B.Male45t54+B.Male55t64+B.FemaleUnder5+B.Female5t9+B.Female10t14+B.Female15t17+B.Female18a19+B.Female20t24+
                      B.Female25t29+B.Female30t34+B.Female35t44+B.Female45t54+B.Female55t64),
    
    BlackPop65t74 = (B.Male65t74+B.Female65t74), 
    
    BlackPop75t84 = (B.Male75t84+B.Female75t84),
    
    BlackPop85Plus = (B.Male85Plus+B.Female85Plus),
    
    HisPopUn65 = (H.MaleUnder5+H.Male5t9+H.Male10t14+H.Male15t17+H.Male18a19+H.Male20t24+H.Male25t29+H.Male30t34+H.Male35t44+
                    H.Male45t54+H.Male55t64+H.FemaleUnder5+H.Female5t9+H.Female10t14+H.Female15t17+H.Female18a19+H.Female20t24+
                    H.Female25t29+H.Female30t34+H.Female35t44+H.Female45t54+H.Female55t64),
    
    HisPop65t74 = (H.Male65t74+H.Female65t74), 
    
    HisPop75t84 = (H.Male75t84+H.Female75t84),
    
    HisPop85Plus = (H.Male85Plus+H.Female85Plus),
    
    WhitePopUn65 = (W.MaleUnder5+W.Male5t9+W.Male10t14+W.Male15t17+W.Male18a19+W.Male20t24+W.Male25t29+W.Male30t34+W.Male35t44+
                      W.Male45t54+W.Male55t64+W.FemaleUnder5+W.Female5t9+W.Female10t14+W.Female15t17+W.Female18a19+W.Female20t24+
                      W.Female25t29+W.Female30t34+W.Female35t44+W.Female45t54+W.Female55t64),
    
    WhitePop65t74 = (W.Male65t74+W.Female65t74), 
    
    WhitePop75t84 = (W.Male75t84+W.Female75t84),
    
    WhitePop85Plus = (W.Male85Plus+W.Female85Plus),
    
    Geography_Type = 'State',
    
    Year = year,
    
    Geography = NAM
    
  )

#Select which columns you want
StateGroupsPop <- StateGroupsPop %>%
  select(Geography_Type, Geography, Year, TotPop, BlackTotPop, HispanicTotPop, WhiteTotPop, TotPopUnder65, HisPopUn65, BlackPopUn65, WhitePopUn65, TotPop65t74, BlackPop65t74,
         HisPop65t74, WhitePop65t74, TotPop75t84, BlackPop75t84, HisPop75t84, WhitePop75t84, TotPop85Plus, BlackPop85Plus, HisPop85Plus, WhitePop85Plus)


##___SAME BUT GETTING NATIONAL DATA_______________________________________________

#Creating a function 
get_census_data_us <- function(years, vars) {
  map_df(years, function(y) {
    get_acs(
      geography = "us",
      variables = vars,
      geometry = FALSE,
      year = y,
      output = "wide",
      survey = "acs5"
    ) %>%
      select(-ends_with("M")) %>%
      mutate(year = y)
  }) %>%
    rename_with(~ gsub("E$", "", .x)) # clean names
}


CensusDataNational <- get_census_data_us(
  years = 2012:2023,
  vars = myvars
)


#______________Group variables together to get population groups you want_______ 
NationalGroupsPop <- CensusDataNational %>%
  mutate (
    TotPopUnder65 = (MaleUnder5+Male5t9+Male10t14+Male15t17+Male18a19+Male20+Male21+Male22t24+Male25t29+Male30t34+
                       Male35t39+Male40t44+Male45t49+Male50t54+MaleAge55t59+MaleAge60t61+MaleAge62t64+
                       FemaleUnder5+Female5t9+Female10t14+Female15t17+Female18a19+Female20+Female21+Female22t24+Female25t29+
                       Female30t34+Female35t39+Female40t44+Female45t49+Female50t54+FemaleAge55t59+FemaleAge60t61+FemaleAge62t64),
    TotPop65t74 = (MaleAge65t66+MaleAge67t69+MaleAge70t74+FemaleAge65t66+FemaleAge67t69+FemaleAge70t74),
    
    TotPop75t84 = (MaleAge75t79+MaleAge80t84+FemaleAge75t79+FemaleAge80t84),
    
    TotPop85Plus = (MaleAge85Plus+FemaleAge85Plus), 
    
    BlackPopUn65 = (B.MaleUnder5+B.Male5t9+B.Male10t14+B.Male15t17+B.Male18a19+B.Male20t24+B.Male25t29+B.Male30t34+B.Male35t44+
                      B.Male45t54+B.Male55t64+B.FemaleUnder5+B.Female5t9+B.Female10t14+B.Female15t17+B.Female18a19+B.Female20t24+
                      B.Female25t29+B.Female30t34+B.Female35t44+B.Female45t54+B.Female55t64),
    
    BlackPop65t74 = (B.Male65t74+B.Female65t74), 
    
    BlackPop75t84 = (B.Male75t84+B.Female75t84),
    
    BlackPop85Plus = (B.Male85Plus+B.Female85Plus),
    
    HisPopUn65 = (H.MaleUnder5+H.Male5t9+H.Male10t14+H.Male15t17+H.Male18a19+H.Male20t24+H.Male25t29+H.Male30t34+H.Male35t44+
                    H.Male45t54+H.Male55t64+H.FemaleUnder5+H.Female5t9+H.Female10t14+H.Female15t17+H.Female18a19+H.Female20t24+
                    H.Female25t29+H.Female30t34+H.Female35t44+H.Female45t54+H.Female55t64),
    
    HisPop65t74 = (H.Male65t74+H.Female65t74), 
    
    HisPop75t84 = (H.Male75t84+H.Female75t84),
    
    HisPop85Plus = (H.Male85Plus+H.Female85Plus),
    
    WhitePopUn65 = (W.MaleUnder5+W.Male5t9+W.Male10t14+W.Male15t17+W.Male18a19+W.Male20t24+W.Male25t29+W.Male30t34+W.Male35t44+
                      W.Male45t54+W.Male55t64+W.FemaleUnder5+W.Female5t9+W.Female10t14+W.Female15t17+W.Female18a19+W.Female20t24+
                      W.Female25t29+W.Female30t34+W.Female35t44+W.Female45t54+W.Female55t64),
    
    WhitePop65t74 = (W.Male65t74+W.Female65t74), 
    
    WhitePop75t84 = (W.Male75t84+W.Female75t84),
    
    WhitePop85Plus = (W.Male85Plus+W.Female85Plus),
    
    Geography_Type = 'National',
    
    Year = year,
    
    Geography = NAM
    
  )

#Select which columns you want
NationalGroupsPop <- NationalGroupsPop %>%
  select(Geography_Type, Geography, Year, TotPop, BlackTotPop, HispanicTotPop, WhiteTotPop, TotPopUnder65, HisPopUn65, BlackPopUn65, WhitePopUn65, TotPop65t74, BlackPop65t74,
         HisPop65t74, WhitePop65t74, TotPop75t84, BlackPop75t84, HisPop75t84, WhitePop75t84, TotPop85Plus, BlackPop85Plus, HisPop85Plus, WhitePop85Plus)


##_________BIND GROUPS TOGETHER_________________________________________________

Bind_Outcome2012_2023 <- bind_rows(CountyGroupsPop, StateGroupsPop, NationalGroupsPop)


##__________PIVOTING TABLES____________________________________________________

Final_Outcome2012_2023 <- Bind_Outcome2012_2023 %>%
  pivot_longer(cols = -c("Geography_Type","Geography","Year"),
               names_to = "AgeGroup", 
               values_to = "Count")
