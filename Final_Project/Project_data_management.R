library(tidyverse)
library(tidymodels)
library(ggplot2)


Econ <- read.csv("Edu_Pov_MHI_UE_Data.csv")
Demog <- read.csv("demographic_data.csv")
Results <- read.csv("2024_US_County_Level_Presidential_Results.csv")

Econ$State <- trimws(Econ$State)
#Convert FIPS IDs into a consistent format

Econ <- Econ |>
mutate(
county_fips = ifelse(
  startsWith(
    Econ$ID.Geography, 
    "05000US0"), 
  gsub(
      "^.*?S0",
      "",
      Econ$ID.Geography), 
  gsub(
    "^.*?S",
    "",
    Econ$ID.Geography)
)
  ) |>
select(county_fips, 
     everything()) |>
subset(select = -ID.Geography)

Results$county_fips <- as.character(Results$county_fips)

Demog$FIPS <- as.character(Demog$FIPS)

Demog <- subset(Demog,
              select = -c(3,4))
Demog_2 <- Demog |>
filter(State != "Alaska")

Econ_2 <- Econ |>
filter(State != "AK")

Results_2 <- Results |>
filter(state_name != "Alaska")

CPR_CT <- c("9110", 
            "Capitol Planning Region, CT", 
            "Capitol Planning Region",
            "CT",
            .912, 
            91541,
            .098,
            .032
            )
GBPR_CT <- c("9120",
             "Greater Bridgeport Planning Region, CT",
             "Greater Bridgeport Planning Region",
             "CT",
             .873,
             87135,
             .113,
             .036
             )
LCRVPR_CT <- c(
  "9130",
  "Lower Connecticut River Valley Planning Region, CT",
  "Lower Connecticut River Valley Planning Region",
  "CT",
  .952,
  101117,
  .071,
  .028
)

NVPR_CT <- c(
  "9140",
  "Naugatuck Valley Planning Region, CT",
  "Naugatuck Valley Planning Region",
  "CT",
  .903,
  86365,
  .114,
  .037
)
NCPR_CT <- c(
  "9150",
  "Northeastern Connecticut Planning Region, CT",
  "Northeastern Connecticut Planning Region",
  "CT",
  .921,
  87564,
  .076,
  .033
)

NHPR_CT <- c(
  "9160",
  "Northwest Hills Planning Region, CT",
  "Northwest Hills Planning Region",
  "CT",
  .941,
  91035,
  .084,
  .03
)

SCCPR_CT <- c(
  "9170",
  "South Central Connecticut Planning Region, CT",
  "South Central Connecticut Planning Region",
  "CT",
  .917,
  86266,
  .125,
  .032
)

SCPR_CT <- c(
  "9180",
  "Southeastern Connecticut Planning Region, CT",
  "Southeastern Connecticut Planning Region",
  "CT",
  .926,
  84185,
  .124,
  .032
)

WCPR_CT <- c(
  "9190",
  "Western Connecticut Planning Region, CT",
  "Western Connecticut Planning Region",
  "CT",
  .917,
  124553,
  .08,
  .028
)

Econ_2 <- rbind(Econ_2,
                CPR_CT,
                GBPR_CT,
                LCRVPR_CT,
                NVPR_CT,
                NCPR_CT,
                NHPR_CT,
                SCCPR_CT,
                SCPR_CT,
                WCPR_CT)

Econ_2 <- Econ_2 |>
  mutate(across(c(HS_Grad_Rate,
                  MHI,
                  Pov_Rate,
                  UE_Rate), as.numeric))

template_row <- Econ_2[Econ_2$county_fips == "11001", ]

# Step 2: Duplicate it for each of the missing FIPS codes
new_fips <- c("11002", "11003", "11004", "11005", "11006", "11007", "11008")
duplicated_rows <- do.call(rbind, 
                           lapply(new_fips, 
                                  function(fips) {
                                    row <- template_row
                                    row$county_fips <- fips
                                    return(row)
                                    }
                                  )
                           )
Econ_2 <- rbind(Econ_2, duplicated_rows)

Econ_2 <- Econ_2 |>
  group_by(State) |>
  mutate(HS_Grad_Rate = ifelse(is.na(HS_Grad_Rate),
                               median(HS_Grad_Rate, na.rm = TRUE),
                               HS_Grad_Rate)) |>
  ungroup()

Results_3 <- Results_2 |>
  left_join(Econ_2, by = "county_fips")

Demog_2 <- Demog_2 |>
  rename(
    county_fips = FIPS
  )

template_row <- Demog_2[Demog_2$county_fips == "11001",]

duplicated_rows <- do.call(rbind, 
                       lapply(new_fips, 
                              function(fips) {
                                row <- template_row
                                row$county_fips <- fips
                                return(row)
                              }
                       )
)
Demog_2 <- rbind(Demog_2,
             duplicated_rows)


Results_fin <- Results_3 |>
  left_join(Demog_2, by = "county_fips")



Results_fin <- Results_fin |>
  subset(select = c(1:11, 
                    14:17,
                    20:26)) |>
  rename(
    County_Name = county_name
  )

TX_HS <- read.csv("Texas_HS.csv")

TX_HS <- TX_HS |>
  mutate(County_Name = recode(County_Name,
                              "DeWitt County" = "Dewitt County",
                              "McCulloch County" = "Mcculloch County", 
                              "McLennan County" = "Mclennan County",  
                              "McMullen County" = "Mcmullen County" 
  ))

Results_fin <- Results_fin |>
  left_join(TX_HS |> select(County_Name, HS_Grad_Rate_TX = HS_Grad_Rate), by = "County_Name") |>
  
  # Step 2: Replace NA in HS_Grad_Rate using coalesce (use value from TX_HS if original is NA)
  mutate(HS_Grad_Rate = coalesce(HS_Grad_Rate, HS_Grad_Rate_TX)) |>
  
  # Step 3: Drop the temporary joined column
  select(-HS_Grad_Rate_TX)

IL_HS <- read.csv("IL_HS_GR_All_SC.csv")

IL_HS_GR <- IL_HS |>
  group_by(County_Name) |>
  summarise(mean_HS_Grad_Rate = mean(HS_Grad_Rate, na.rm = TRUE))

IL_HS_GR <- IL_HS_GR |>
  mutate(County_Name = recode(County_Name,
                              "Dekalb County" = "DeKalb County",
                              "Dewitt County" = "De Witt County",
                              "Dupage County" = "DuPage County",
                              "La Salle County" = "LaSalle County",
                              "Saint Clair County" = "St. Clair County"
  ))

Results_fin <- Results_fin |>
  left_join(
    IL_HS_GR, 
    by = "County_Name") |>
  mutate(
    HS_Grad_Rate = if_else(
      state_name == "Illinois" & is.na(
        HS_Grad_Rate),
      mean_HS_Grad_Rate,
      HS_Grad_Rate)
    ) |>
  select(
    -mean_HS_Grad_Rate
    )

Results_fin$HS_Grad_Rate[is.na(Results_fin$HS_Grad_Rate)] <- mean(TX_HS$HS_Grad_Rate, na.rm = T)

Results_fin <- Results_fin |>
  mutate(county_fips = str_pad(county_fips,
                               width = 5, 
                               side = "left",
                               pad = "0"))
Results_fin <- Results_fin |>
  mutate(
    Per_White = White.Alone/Total.Race.Responses,
    Per_Black = Black.or.African.American.Alone/Total.Race.Responses,
    Per_Latino = Hispanic.or.Latino/Total.Race.Responses
  )

Results_fin <- Results_fin |>
  mutate(
    HS_Grad_Rate = ifelse(HS_Grad_Rate > 1,
                          HS_Grad_Rate/100,
                          HS_Grad_Rate))
write.csv(Results_fin, "Election_Results.csv", row.names =FALSE )
