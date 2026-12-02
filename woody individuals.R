#script to switch from implied to absolute scoring
library(tidyverse)
library(dplyr)
library(stringr)

##APRIL
april_map <- read.csv("GP Invasives mapping_processing(Sheet1).csv")
april_map<-april_map%>%
  select(What.grid.square.are.you.reporting.on..choose.1.49., Sample.Point.1,Sample.Point.2,
         Sample.Point.3, Sample.Point.4,Sample.Point.5,Sample.Point.6,Sample.Point.7, Think.about.the.distribution.of.woodies.in.the.grid.section..Are.they.mostly...,
         How.tall.is.the.tallest.invasive.woody.plant.in.this.grid.section., Of.the.multiflora.rose.in.this.grid.section..select.from.the.following.)

april_map<-april_map%>%
  rename(
    grid_id = What.grid.square.are.you.reporting.on..choose.1.49.,
    point_one = Sample.Point.1,
    point_two = Sample.Point.2,
    point_three = Sample.Point.3,
    point_four = Sample.Point.4,
    point_five = Sample.Point.5,
    point_six = Sample.Point.6,
    point_seven = Sample.Point.7
  )

april_map <- april_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_remove("\\?") %>%   # remove question marks
                  str_trim()              # remove leading/trailing spaces
  ))
april_map <- april_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_replace_all("[^[:alnum:]\\-\\+ ]", "") %>% 
                  str_trim()
  ))

april_ind <- april_map %>%
  mutate(across(starts_with("point_"), ~ case_when(
    .x == "0 individuals present" ~ 0,
    .x == "1-25 individuals present" ~ 12.5,
    .x == "25-50 individuals present" ~ 37.5,
    .x == "50-100 individuals present" ~ 75,
    .x == "100+ individuals present" ~ 100,
    TRUE ~ NA_real_
  )))

#combines grid_id 25
april_ind <- april_ind %>%
  group_by(grid_id) %>%
  summarise(across(starts_with("point_"), ~ first(na.omit(.x))),
            .groups = "drop")

#creating sum of scores
april_ind <- april_ind %>%
  mutate(april_individuals = rowSums(across(starts_with("point_")), na.rm = TRUE))



########
#JUNE
june_map <- read.csv(
  "invasives_map_processing(june) (2).csv"
)

june_map<-june_map%>%
  select(What.grid.square.are.you.reporting.on..choose.1.49., Sample.Point.1..don.t.forget.your.photo.point.,Sample.Point.2,
         Sample.Point.3, Sample.Point.4,Sample.Point.5,Sample.Point.6,Sample.Point.7...don.t.forget.your.photo.point., Think.about.the.distribution.of.woodies.in.the.grid.section..Are.they.mostly...,
         How.tall.is.the.tallest.invasive.woody.plant.in.this.grid.section., Of.the.multiflora.rose.in.this.grid.section..select.from.the.following.)

june_map<-june_map%>%
  rename(
    grid_id = What.grid.square.are.you.reporting.on..choose.1.49.,
    point_one = Sample.Point.1..don.t.forget.your.photo.point.,
    point_two = Sample.Point.2,
    point_three = Sample.Point.3,
    point_four = Sample.Point.4,
    point_five = Sample.Point.5,
    point_six = Sample.Point.6,
    point_seven = Sample.Point.7...don.t.forget.your.photo.point.
  )



june_map <- june_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_remove("\\?") %>%   # remove question marks
                  str_trim()              # remove leading/trailing spaces
  ))
june_map <- june_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_replace_all("[^[:alnum:]\\-\\+ ]", "") %>% 
                  str_trim()
  ))

june_ind <- june_map %>%
  mutate(across(starts_with("point_"), ~ case_when(
    .x == "0 individuals present" ~ 0,
    .x == "1-25 individuals present" ~ 12.5,
    .x == "25-50 individuals present" ~ 37.5,
    .x == "50-100 individuals present" ~ 75,
    .x == "100+ individuals present" ~ 100,
    TRUE ~ NA_real_
  )))

june_ind <- june_ind %>%
  mutate(june_individuals = rowSums(across(starts_with("point_")), na.rm = TRUE))

#adding in the july scores from 32 and 33 for JUNE
june_ind <- june_ind %>%
  add_row(
    grid_id = 32,
    point_one = 12.5,
    point_two = 12.5,
    point_three = 0,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 12.5,
    point_seven = 0,
    june_individuals = 62.5
  )

june_ind <- june_ind %>%
  add_row(
    grid_id = 33,
    point_one = 12.5,
    point_two = 12.5,
    point_three = 37.5,
    point_four = 0,
    point_five = 12.5,
    point_six = 12.5,
    point_seven = 37.5,
    june_individuals = 125
  )
#############################################################################
#JULY
july_map <- read.csv(
  "invasives_map_processing(july).csv"
)

july_map<-july_map%>%
  rename(
    grid_id = What.grid.square.are.you.reporting.on..choose.1.49.,
    point_one = Sample.Point.1..don.t.forget.your.photo.point.,
    point_two = Sample.Point.2,
    point_three = Sample.Point.3,
    point_four = Sample.Point.4,
    point_five = Sample.Point.5,
    point_six = Sample.Point.6,
    point_seven = Sample.Point.7...don.t.forget.your.photo.point.
  )

#cleaning data
july_map <- july_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_remove("\\?") %>%   # remove question marks
                  str_trim()              # remove leading/trailing spaces
  ))
july_map <- july_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_replace_all("[^[:alnum:]\\-\\+ ]", "") %>% 
                  str_trim()
  ))

july_ind <- july_map %>%
  mutate(across(starts_with("point_"), ~ case_when(
    .x == "0 individuals present" ~ 0,
    .x == "1-25 individuals present" ~ 12.5,
    .x == "25-50 individuals present" ~ 37.5,
    .x == "50-100 individuals present" ~ 75,
    .x == "100+ individuals present" ~ 100,
    TRUE ~ NA_real_
  )))

#creating sum of scores
july_ind <- july_ind %>%
  mutate(july_individuals = rowSums(across(starts_with("point_")), na.rm = TRUE))

#adding grid 34
july_ind <- july_ind %>%
  add_row(
    grid_id = "34",
    point_one = 12.5,
    point_two = 37.5,
    point_three = 37.5,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 12.5,
    point_seven = 12.5,
    july_individuals = 137.5)

#adding grid 35
july_ind <- july_ind %>%
  add_row(
    grid_id = "35",
    point_one = 12.5,
    point_two = 12.5,
    point_three = 12.5,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 0,
    point_seven = 12.5,
    july_individuals = 75)

#adding grid 36
july_ind <- july_ind %>%
  add_row(
    grid_id = "36",
    point_one = 0,
    point_two = 12.5,
    point_three = 12.5,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 0,
    point_seven = 37.5,
    july_individuals = 87.5)

#removing duplicate #17j
july_ind<- july_ind %>%
  slice(-18)

july_ind<- july_ind %>%
  slice(-48)

#averaging duplicate 27
july_ind <- july_ind %>%
  group_by(grid_id) %>%
  mutate(
    july_individuals = mean(july_individuals, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  distinct(grid_id, .keep_all = TRUE)

##################################################################################################################
#SEPTEMBER
september_map <- read.csv(
  "invasives_map_processing(september).csv"
)
september_map<-september_map%>%
  rename(
    grid_id = What.grid.square.are.you.reporting.on..choose.1.49.,
    point_one = Sample.Point.1..don.t.forget.your.photo.point.,
    point_two = Sample.Point.2,
    point_three = Sample.Point.3,
    point_four = Sample.Point.4,
    point_five = Sample.Point.5,
    point_six = Sample.Point.6,
    point_seven = Sample.Point.7...don.t.forget.your.photo.point.
  )

#cleaning data
september_map <- september_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_remove("\\?") %>%   # remove question marks
                  str_trim()              # remove leading/trailing spaces
  ))
september_map <- september_map %>%
  mutate(across(starts_with("point_"), ~ 
                  .x %>%
                  str_replace_all("[^[:alnum:]\\-\\+ ]", "") %>% 
                  str_trim()
  ))

september_ind <- september_map %>%
  mutate(across(starts_with("point_"), ~ case_when(
    .x == "0 individuals present" ~ 0,
    .x == "1-25 individuals present" ~ 12.5,
    .x == "25-50 individuals present" ~ 37.5,
    .x == "50-100 individuals present" ~ 75,
    .x == "100+ individuals present" ~ 100,
    TRUE ~ NA_real_
  )))

#creating sum of scores
september_ind <- september_ind %>%
  mutate(sept_individuals = rowSums(across(starts_with("point_")), na.rm = TRUE))

#getting rid of duplicate surveys by deleting a row
september_ind <- september_ind[-21, ]

#taking out unnessessary columns
september_ind<-september_ind %>%
  select(-c(Think.about.the.distribution.of.woodies.in.the.grid.section..Are.they.mostly..., How.tall.is.the.tallest.invasive.woody.plant.in.this.grid.section.,Of.the.multiflora.rose.in.this.grid.section..select.from.the.following.))

#sections 17 and 18 got skipped. Adding rows for them and keeping the same score as they got in july
#both have been average/yellow colored throughout the season
#using function add_row

september_ind <- september_ind %>%
  add_row(
    Date.Collected = 46295,
    Collector.Name = "Saskia Campbell",
    grid_id = 17,
    point_one = 12.5,
    point_two = 12.5,
    point_three = 12.5,
    point_four = 37.5,
    point_five = 12.5,
    point_six = 12.5,
    point_seven = 12.5,
    sept_individuals = 112.5
  )

september_ind <- september_ind %>%
  add_row(
    Date.Collected = 46295,
    Collector.Name = "Saskia Campbell",
    grid_id = 18,
    point_one = 12.5,
    point_two = 12.5,
    point_three = 12.5,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 12.5,
    point_seven = 12.5,
    sept_individuals = 87.5
  )

september_ind <- september_ind %>%
  add_row(
    Date.Collected = 46295,
    Collector.Name = "Saskia Campbell",
    grid_id = 21,
    point_one = 12.5,
    point_two = 12.5,
    point_three = 12.5,
    point_four = 12.5,
    point_five = 12.5,
    point_six = 0,
    point_seven = 12.5,
    sept_individuals = 75
  )





##################################################################################
#combining number of indivduals from each month into one
#cleaning months up for purpose of combining 4 dataframes into 1
april_ind<-april_ind%>%
  select(grid_id, april_individuals)

june_ind<-june_ind%>%
  select(grid_id, june_individuals)

july_ind<-july_ind%>%
  select(grid_id, july_individuals)

september_ind<-september_ind%>%
  select(grid_id, sept_individuals)



#july had two scores for section 15. Taking the average of the two
july_ind <- july_ind %>%
  group_by(grid_id) %>%
  summarise(
    across(where(is.numeric), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  )

#joining them together
april_ind <- april_ind %>%
  mutate(grid_id = as.character(grid_id))
june_ind <- june_ind %>%
  mutate(grid_id = as.character(grid_id))
july_ind <- july_ind %>%
  mutate(grid_id = as.character(grid_id))
september_ind <- september_ind %>%
  mutate(grid_id = as.character(grid_id))


individuals_score <- april_ind %>%
  left_join(june_ind, by = "grid_id") %>%
  left_join(july_ind, by = "grid_id") %>%
  left_join(september_ind, by = "grid_id")

#adding in corresponding field names
field_to_grid<-read.csv("field to grid_id.csv")

field_to_grid <- field_to_grid %>%
  mutate(grid_id = as.character(grid_id))

individuals_score<-individuals_score %>%
  left_join(field_to_grid, by = "grid_id")

##################################################################################
#reading in impact and labor/treatment record
labor_and_impact<-read.csv("labor_and_impact.csv")


labor_and_impact <- labor_and_impact %>%
  mutate(Field = tolower(Field))

#tallying up different types of impacts)

impact_count <- labor_and_impact %>%
  group_by(grid_id, impact.type) %>%
  summarise(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = impact.type,
    values_from = count,
    values_fill = 0
  )

#making a total_impacts column
impact_count <- impact_count %>%
  mutate(total_mech_impacts = rowSums(across(c(
    `rotary mow`,
    `small machinery mow`,
    `hand work`
  ))))

#hours

labor_and_impact <- labor_and_impact %>%
  mutate(hours = as.numeric(hours))
total_hours <- labor_and_impact %>%
  group_by(grid_id) %>%
  summarise(
    total_hours = sum(hours, na.rm = TRUE),
    .groups = "drop"
  )

#now can add total hours, impact types to invasives_score

total_hours <- total_hours %>%
  mutate(grid_id = as.character(grid_id))

impact_count <- impact_count %>%
  mutate(grid_id = as.character(grid_id))
individuals_score <- individuals_score %>%
  left_join(total_hours, by = "grid_id") %>%
  left_join(impact_count, by = "grid_id")

individuals_score<-individuals_score%>%
  mutate(total_impacts = total_mech_impacts + graze)

#calculating difference in scores from beginning to end of season
#(21 didn't get a score in september so its april-july)
individuals_score <- individuals_score %>%
  mutate(score_dif = if_else(
    is.na(sept_individuals),
    april_individuals - july_individuals,
    april_individuals - sept_individuals
  ))

score_dif <- individuals_score %>%
  select(field, grid_id, score_dif, total_impacts)

ggplot(individuals_score, 
       aes(x = factor(grid_id), y = score_dif,
           fill = score_dif > 0)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c("TRUE" = "darkseagreen4", 
               "FALSE" = "indianred3"),
    labels = c("FALSE" = "Increase or no change",
               "TRUE" = "Decrease"),
    name = "Change"
  ) +
  labs(
    title = "Change in invasive score from April to Sept",
    x = "Grid Section",
    y = "April Score - September Score"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 0.5))
#######################################################################
#pivoting longer to make a paired dot plot

# Reshape data
individuals_long <- individuals_score %>%
  select(grid_id, april_individuals, sept_individuals) %>%
  pivot_longer(
    cols = c(april_individuals, sept_individuals),
    names_to = "month",
    values_to = "individuals"
  ) %>%
  mutate(
    month = case_when(
      month == "april_individuals" ~ "April",
      month == "sept_individuals" ~ "September"
    )
  )

# Create graph
ggplot(individuals_long,
       aes(x = factor(grid_id, levels = 1:49),
           y = individuals, group = grid_id)) +
  geom_line(color = "gray60") +
  geom_point(aes(color = month), size = 2.5) +
  geom_text(
    aes(label = individuals),
    vjust = -0.8,
    size = 2.5
  ) +
  scale_x_discrete(
    limits = as.character(1:49),
    breaks = as.character(1:49)
  ) +
  scale_color_manual(
    values = c("April" = "darkseagreen4",
               "September" = "indianred3")
  ) +
  labs(
    title = "Individual Invasive Species Counts: April vs. September",
    x = "Grid Section",
    y = "Number of Individuals",
    color = "Month"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 0.5)
  )
##########################################################################

#graph for score_diff and number of impacts
ggplot(score_dif,
       aes(x = total_impacts, y = score_dif)) +
  geom_point() +
  labs(
    x = "Total Number of Impacts",
    y = "April to Sept individuals change",
    title = "Relationship Between Impacts and # of invasives"
  )

#finding line of best fit
#removing outliers
score_dif_clean <- score_dif %>%
  filter(!grid_id %in% c(28, 19))

ggplot(score_dif_clean,
       aes(x = total_impacts, y = score_dif)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    x = "Total Number of Impacts",
    y = "April to September Individuals Change",
    title = "Relationship Between Impacts and Invasive Species"
  ) +
  theme_minimal()

#########################
#creating a graph for each grid section and ploting # individuals thru the season

#pivot long again
individuals_long2 <- individuals_score %>%
  pivot_longer(
    cols = c(april_individuals, june_individuals,
             july_individuals, sept_individuals),
    names_to = "month",
    values_to = "individuals"
  ) %>%
  mutate(
    month = factor(
      month,
      levels = c("april_individuals", "june_individuals",
                 "july_individuals", "sept_individuals"),
      labels = c("April", "June", "July", "September")
    )
  )

#then graph
ggplot(individuals_long2,
       aes(x = month, y = individuals, group = 1)) +
  geom_line(color = "gray60") +
  geom_point(aes(color = month), size = 2.5) +
  facet_wrap(~ grid_id, ncol = 7) +
  scale_color_manual(
    values = c(
      "April" = "darkseagreen4",
      "June" = "goldenrod2",
      "July" = "darkorange2",
      "September" = "indianred3"
    )
  ) +
  labs(
    title = "Invasive Species Individuals by Grid Section",
    x = "Sampling Month",
    y = "Number of Individuals"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 9)
  )
