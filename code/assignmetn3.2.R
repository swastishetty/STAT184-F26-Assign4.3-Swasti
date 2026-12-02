library(dplyr)
library(tidyr)

armed <- read.csv(file.choose()) %>%
  filter(!is.na(Frequency), !is.na(Rank)) %>%
  mutate(Frequency = as.integer(Frequency)) %>%
  uncount(Frequency)

make_table <- function(sex_name) {
  soldiers <- filter(armed, Sex == sex_name)
  
  counts <- table(soldiers$Branch, soldiers$Rank)
  totals <- addmargins(counts)
  
  rownames(totals)[nrow(totals)] <- "Total"
  colnames(totals)[ncol(totals)] <- "Total"
  
  percentages <- totals / sum(counts) * 100
  
  table_to_show <- matrix(
    sprintf("%d (%.1f%%)", as.vector(totals), as.vector(percentages)),
    nrow = nrow(totals),
    dimnames = dimnames(totals)
  )
  
  table_to_show
}

male_table <- make_table("Male")
female_table <- make_table("Female")

cat("Male Soldiers\n")
print(male_table, quote = FALSE)

cat("\nFemale Soldiers\n")
print(female_table, quote = FALSE)


View(as.data.frame(male_table))
View(as.data.frame(female_table))

library(gt)
library(tibble)

format_table <- function(x, title, sex) {
  as.data.frame(x, check.names = FALSE) |>
    rownames_to_column("Branch") |>
    gt() |>
    tab_header(
      title = title,
      subtitle = paste("Cells show count and percent of all", sex, "soldiers")
    )
}

male_pretty <- format_table(male_table, "Male Soldiers by Branch and Rank", "male")
female_pretty <- format_table(female_table, "Female Soldiers by Branch and Rank", "female")

print(male_pretty)
print(female_pretty)