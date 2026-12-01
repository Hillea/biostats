library(tidyverse)
responses <- read_csv("Data/responses.csv") 
qformats <- read_csv("Data/qformats.csv")
scoring <- read_csv("Data/scoring.csv")
pinfo <- read_csv("Data/pinfo.csv")


rlong <- 
  responses %>% 
  pivot_longer(
    cols = Q1:Q10, # we can select a range of column names
    # cols = starts_with("Q"), # alternative
    names_to = "Question", 
    values_to = "Response"
  )

rlong2 <- 
  inner_join(
    x = rlong, 
    y = qformats, 
    by = "Question"
  )

rscores <- 
  rlong2 %>% 
  inner_join(
    scoring, 
    c("QFormat", "Response")
  )


################# Data Viz 
# library(tidyverse) 

dat <- read_csv("Data/ahi-cesd.csv")
pinfo <- read_csv("Data/participant-info.csv")


all_dat <- 
  dat %>% 
  inner_join(
    pinfo, # combine dat with pinfo
    by = c("id", "intervention") # common variables that tell R which data belongs together
  ) %>% 
  arrange(id, occasion) #joining messes up the order of the data frame => arrange again

# we throw out several variables even though they would be important for a comprehensive data analysis
summarydata <- 
  all_dat %>% 
  select(
    id, ahiTotal, cesdTotal, # ID & questionnaire scores
    sex, age, educ, income # demographic variables
  ) 

summarydata2 <- 
  summarydata %>% 
  mutate(
    sex = if_else(sex == 1, "female", "male") %>% as_factor(), #wrong if non-binary entries exist
    educ = educ %>% 
      case_match(
        1 ~ "no graduation",
        2 ~ "school graduation",
        3 ~ "vocational training",
        4 ~ "bachelor's degree",
        5 ~ "post grad"
      ) %>%
      as_factor(), # need to transform to factor in the end
    income = income %>% 
      case_match(1 ~ "low", 2 ~ "middle", 3 ~ "high") %>% 
      as_factor()
  )
