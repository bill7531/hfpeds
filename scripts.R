library(dmetar)
library(meta)
library(esc)
library(tidyverse)
library(openxlsx)
library(metafor)
library(dbplyr)
library(RTSA)
library(estmeansd)

df <- read.xlsx("data.xlsx")

#REINTUBATION

reintubation_data <- df %>% 
  filter(grepl("Reintubation", outcome, ignore.case = TRUE)) %>%
  mutate(
    duration_val = as.numeric(str_extract(outcome, "(?<=\\()\\d+")),
    unit = str_extract(outcome, "[hd](?=\\))"),
    duration_hrs = case_when(
      unit == "d" ~ duration_val * 24,
      unit == "h" ~ duration_val,
      TRUE ~ 9999
    ),
    # Combine the c1 and c2 groups for Goel
    c1 = ifelse(!is.na(c2), c1 + c2, c1),
    n.c1 = ifelse(!is.na(n.c2), n.c1 + n.c2, n.c1),
    
    # Create the new Subgroup categorical variable based on group.c1
    # If the control string contains "COT", classify as "COT", otherwise "NIV/CPAP/BiPAP"
    control_type = ifelse(grepl("COT", group.c1, ignore.case = TRUE), 
                          "COT", 
                          "NIV/CPAP/BiPAP")
  ) %>%
  arrange(author, year, desc(duration_hrs)) %>%
  distinct(author, year, .keep_all = TRUE)

# 3. Run the Meta-Analysis with Subgrouping
meta_reint <- metabin(
  event.e = hf,
  n.e = n.hf,
  event.c = c1,
  n.c = n.c1,
  data = reintubation_data,
  studlab = paste(author, year),
  sm = "RR", 
  method = "MH", 
  random = TRUE,
  common = FALSE, # Hides the overall fixed effect calculation
  
  # === SUBGROUP ARGUMENTS ===
  subgroup = control_type,       # The column defining the subgroups
  print.subgroup.name = FALSE    # Keeps the plot labels clean
)

# 4. Generate the Forest Plot
forest(meta_reint, 
       leftcols = c("studlab", "outcome", "event.e", "n.e", "event.c", "n.c"),
       leftlabs = c("Study", "Timepoint", "HFNC Events", "Total", "Control Events", "Total"),
       text.random = "Overall (Random Effects)",
       smlab = "Risk Ratio for Reintubation",
       common = FALSE, # Hides the fixed effect diamond
       col.square = "blue",
       col.diamond = "maroon",
       col.diamond.subgroup = "gray") # Sets subgroup diamond colors
