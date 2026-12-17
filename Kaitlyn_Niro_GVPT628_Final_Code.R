# install.packages("tidyverse")
library(tidyverse)
# install.packages("haven")
library(haven)
# install.packages("survey")
library(survey)
# install.packages("srvyr")
library(srvyr)
# install.packages ("gtsummary")
library(gtsummary)


# load in data for wave 155
pew_wave_155 <- read_dta(here::here("31122113.dta"))


# load in data for wave 159
file <- here::here("W159_Nov24.zip")
unzip(file, exdir = here::here())
pew_wave_159 <- read_sav(here::here("W159_Nov24", "ATP W159.sav"))

# select potential variables of interest from wave 155
# full questions associated with variables are listed in the codebook for wave 155
pew_wave_155 <- pew_wave_155 |>
  select(
    qkey,
    form_w155,
    weight_w155,
    group_trust_a_w155,
    group_trust_b_w155,
    group_trust_c_w155,
    group_trust_d_w155,
    mainsource_main_w155,
    campnii_w155,
    stoptalk_w155,
    elect_most_w155,
    camp20news_a_w155,
    camp20news_b_w155,
    camp20news_c_w155,
    camp20news_d_w155,
    camp20news_e_w155,
    camp20news_f_w155,
    camp20news_g_w155,
    camp20news_h_w155,
    f_cdivision,
    f_agecat,
    f_gender,
    f_educcat2, 
    f_racecmb, 
    f_relig,
    f_party_final,
    f_partyln_final,
    f_partysumideo_final,
    f_ideo,
    f_reg, 
    f_inc_tier2,
    f_intfreq)

# select potential variables of interest from wave 159
# full questions associated with variables are listed in the codebook for wave 159
pew_wave_159 <- pew_wave_159 |>
  select(
    QKEY,
    FORM_W159,
    WEIGHT_W159_VOTE,
    WEIGHT_W159,
    SATIS_W159,
    VOTED_W159,
    VOTEGEN_POST_W159,
    VOTEGEN_POSTNON_W159,
    CONG_POST_W159,
    FEEL_COUNTRY_PROUD_W159,
    THERMTRUMP_W159,
    THERMBIDEN_W159,
    THERMHARRIS_W159,
    REPRSNTREP_W159,
    REPRSNTDEM_W159,
    F_PARTY_FINAL, 
    F_PARTYSUMIDEO_FINAL,
    F_IDEO,
    F_PARTYSTR_FINAL,
    VOTESTATUS2024) 


# join two waves together on "qkey," unique id for each individual in the panel
pew_joined <- pew_wave_155 |>
  inner_join(pew_wave_159, by = c("qkey" = "QKEY")) |>
  mutate(
    # transform necessary variable into factors
    # recode don't knows, refused, blanks, etc into NA values
    group_trust_a_w155 = as_factor(group_trust_a_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    group_trust_b_w155 = as_factor(group_trust_b_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    group_trust_c_w155 = as_factor(group_trust_c_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    group_trust_d_w155 = as_factor(group_trust_d_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    mainsource_main_w155 = as_factor(mainsource_main_w155)|>
      fct_recode(NULL = "refused/web blank"),
    
    campnii_w155 = as_factor(campnii_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    stoptalk_w155 = as_factor(stoptalk_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    elect_most_w155 = as_factor(elect_most_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_a_w155 = as_factor(camp20news_a_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_b_w155 = as_factor(camp20news_b_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_c_w155 = as_factor(camp20news_c_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_d_w155 = as_factor(camp20news_d_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_e_w155 = as_factor(camp20news_e_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_f_w155 = as_factor(camp20news_f_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_g_w155 = as_factor(camp20news_g_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    camp20news_h_w155 = as_factor(camp20news_h_w155) |>
      fct_recode(NULL = "don't know/refused/web blank"),
    
    f_cdivision = as_factor(f_cdivision),
    
    f_agecat = as_factor(f_agecat) |>
      fct_recode(NULL = "refused"),
    
    f_gender = as_factor(f_gender) |>
      fct_recode(NULL = "refused"),
    
    f_educcat2 = as_factor(f_educcat2) |>
      fct_recode(NULL = "refused"),
    
    f_racecmb = as_factor(f_racecmb) |>
      fct_recode(NULL = "refused"),
    
    f_relig = as_factor(f_relig) |>
      fct_recode(NULL = "refused"),
    
    f_party_final_w155 = as_factor(f_party_final) |>
      fct_recode(NULL = "refused"),
    
    f_partyln_final_w155 = as_factor(f_partyln_final) |>
      fct_recode(NULL = "refused"),
    
    f_partysumideo_final_w155 = as_factor(f_partysumideo_final) |>
      fct_recode(NULL = "refused either f_ideo or f_partysum_final"),
    
    f_ideo_w155 = as_factor(f_ideo) |>
      fct_recode(NULL = "refused"),
    
    f_reg = as_factor(f_reg),
    
    f_inc_tier2 = as_factor(f_inc_tier2) |>
      fct_recode(NULL = "refused"),
    
    f_intfreq = as_factor(f_intfreq) |>
      fct_recode(NULL = "refused"),
    
    f_partystr_final_w159 = as_factor(F_PARTYSTR_FINAL) |>
      fct_recode(NULL = "Refused"),
    
    f_party_final_w159 = as_factor(F_PARTY_FINAL) |>
      fct_recode(NULL = "Refused"),
    
    f_partysumideo_final_w159 = as_factor(F_PARTYSUMIDEO_FINAL) |>
      fct_recode(NULL = "Refused either F_IDEO or F_PARTYSUM_FINAL"),
    
    f_ideo_w159 = as_factor(F_IDEO) |>
      fct_recode(NULL = "Refused"),
    
    votestatus2024 = as_factor(VOTESTATUS2024) |>
      fct_recode(NULL = "Refused/Missing name/Nonrespondent"),
    
    voted_w159 = as_factor(VOTED_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    # use case_when() to recode presidential preference
    votegen_post_w159 = case_when(
      VOTEGEN_POST_W159 == 1 ~ "Donald Trump",
      VOTEGEN_POST_W159 == 2 ~ "Kamala Harris",
      
      # group independent/third party candidates into a group titled "Another Candidate"
      VOTEGEN_POST_W159 %in% (3:8) ~ "Another Candidate",
      VOTEGEN_POST_W159 == 9 ~ "Did Not Vote",
      
      # recode the code 99 into NA; represents refused, etc.
      VOTEGEN_POST_W159 == 99 ~ NA),
    
    # tranform variable into a factor and reorder categories
    votegen_post_w159 = as_factor(votegen_post_w159)|>
      fct_relevel("Kamala Harris", "Donald Trump", "Another Candidate", "Did Not Vote"),
    
    votegen_postnon_w159 = case_when(
      VOTEGEN_POSTNON_W159 == 1 ~ "Donald Trump",
      VOTEGEN_POSTNON_W159 == 2 ~ "Kamala Harris",
      VOTEGEN_POSTNON_W159 %in% (3:8) ~ "Another Candidate",
      VOTEGEN_POSTNON_W159 == 99 ~ NA),
    
    votegen_postnon_w159 = as_factor(votegen_postnon_w159)|>
      fct_relevel("Kamala Harris", "Donald Trump", "Another Candidate"),
    
    cong_post_w159 = as_factor(CONG_POST_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    satis_w159 = as_factor(SATIS_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    feel_country_proud_w159 = as_factor(FEEL_COUNTRY_PROUD_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    reprsntdem_w159 = as_factor(REPRSNTDEM_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    reprsntrep_w159 = as_factor(REPRSNTREP_W159) |>
      fct_recode(NULL = "Don't know/Refused/Web blank"),
    
    # feeling thermometers:
    # transform into a numeric variable
    # if the value is over 100 (997 represents an out of range response), code as NA
    thermtrump_w159 = case_when(as.numeric(THERMTRUMP_W159) >100 ~ NA,
                                .default = as.numeric(THERMTRUMP_W159)),
    
    thermbiden_w159 = case_when(as.numeric(THERMBIDEN_W159) >100 ~ NA,
                                .default = as.numeric(THERMBIDEN_W159)),
    
    thermharris_w159 = case_when(as.numeric(THERMHARRIS_W159) >100 ~ NA,
                                .default = as.numeric(THERMHARRIS_W159)),
    
    # create variable "actual_intended_vote" that combines votegen_post_w159 and votegen_postnon_w159
    # represents the actual or intended vote of an individual
    # if a individual did not vote, cross references their response of who they would vote for from votegen_postnon_w159
    actual_intended_vote = if_else(votegen_post_w159 == 9 | is.na(votegen_post_w159), votegen_postnon_w159, votegen_post_w159)
    ) |>
  
  # renamed wave 159 variables, so drop the following categories to clear clutter 
  select(
    -SATIS_W159,
    -VOTED_W159,
    -VOTEGEN_POST_W159,
    -VOTEGEN_POSTNON_W159,
    -CONG_POST_W159,
    -FEEL_COUNTRY_PROUD_W159,
    -THERMTRUMP_W159,
    -THERMBIDEN_W159,
    -THERMHARRIS_W159,
    -REPRSNTREP_W159,
    -REPRSNTDEM_W159,
    -F_PARTYSTR_FINAL,
    -VOTESTATUS2024,
    -F_PARTY_FINAL, 
    -F_PARTYSUMIDEO_FINAL,
    -F_IDEO,
    -f_ideo,
    -f_party_final,
    -f_partyln_final, 
    -f_partysumideo_final) 

# identify weighting variables
wt_vars <- c("weight_w155", "WEIGHT_W159_VOTE", "WEIGHT_W159")

pew_joined <- pew_joined|>
  # converts any missing values (refused, don't know, etc) that may have been missed into NA values
  zap_missing()|>
  # recodes weighting variables into numeric
  mutate(across(all_of(wt_vars), .fns=~as.numeric(.x)))

svypew_155<-pew_joined|>
  as_survey_design(
    ids = 1,
    # specify weights -- want to use weights for wave 155 for tables that just use 155 data
    weight=weight_w155)

# set up survey design
svypew_159<-pew_joined|>
  as_survey_design(
    ids = 1,
    # specify weights -- want to use weights for wave 159 for tables that just use 159 data
    weight=WEIGHT_W159)


svypew_vote <- pew_joined |>
  as_survey_design(
    ids = 1,
    # for questions referencing voting, need to weight by pop who actually vote
    weight=WEIGHT_W159_VOTE)


# create table for vote choice, using weights from wave 159 to match 2024 vote targets 
table1<- svypew_vote|>
  # select variable for who a respondent voted for
  select(votegen_post_w159)|>
  tbl_svysummary(
    label = list(votegen_post_w159 = "In the 2024 presidential election, who did you vote for?"),
  ) |>
  # add source and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 159") |>
  modify_caption("**_Table 1: Vote in the 2024 Presidential Election_**")


# create table for the ways respondents get political and election news
# question from wave 155, so need to use 155 weights
table2<- svypew_155 |>
  select(elect_most_w155) |>
  tbl_svysummary(
    label = list(elect_most_w155 = "What is the most common way you get political and election news?"),
  ) |>
  # add source and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155") |>
  modify_caption("**_Table 2: How Do Respondents Get Political and Election News_**")


# create table for vote vs frequency of news consumption
# use weights to match 2024 vote targets
table3 <- svypew_vote |>
  # select variables of interest
  select(campnii_w155, votegen_post_w159)|>
  # puts frequency of news consumption in columns and vote on the rows
  tbl_svysummary(by = campnii_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  # add source, header, and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**How closely have you been following news about candidates for the 2024 presidential election?**") |>
  modify_caption("**_Table 3: Vote Choice and News Consumption_**")


# create table for vote vs methods of news consumption
table4 <- svypew_vote |>
  select(elect_most_w155, votegen_post_w159)|>
  tbl_svysummary(by = elect_most_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  # add source, header, and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**What is the most common way you get political and election news?**") |>
  modify_caption("**_Table 4: Vote Choice and Election News Source Consumption_**")


# create table for party id vs methods of news consumption to compare if trend is just for vote choice
table5 <- svypew_155 |>
  select(elect_most_w155, f_party_final_w155)|>
  tbl_svysummary(by = elect_most_w155,
                 label = list(f_party_final_w155 = "What Party Do You Identify As"))|>
  # add source, header, and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 ") |>
  modify_spanning_header(all_stat_cols() ~ "**What is the most common way you get political and election news?**")|>
  modify_caption("**_Table 5: Party Identification and Election News Source Consumption_**")
  

# create table for vote vs trust in national news
table6 <- svypew_vote |>
  select(group_trust_a_w155, votegen_post_w159)|>
  tbl_svysummary(by = group_trust_a_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  # add source, header, and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**How much, if at all, do you trust the information you get from national news organizations?**") |>
  modify_caption("**_Table 6: Vote Choice and Trust in National News_**")


# create table for vote vs trust in social media
table7 <- svypew_vote |>
  select(group_trust_d_w155, votegen_post_w159)|>
  tbl_svysummary(by = group_trust_d_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  # add source, header, and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**How much, if at all, do you trust the information you get from social media sites, such as Facebook, X (formerly Twitter), or YouTube?**") |>
  modify_caption("**_Table 7: Vote Choice and Trust in Social Media_**")

#############
### tables by vote source 
# cut from analysis 

svypew_vote |>
  select(camp20news_a_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_a_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**Please indicate whether each of the following is a source of political and election news for you: Fox News/Fox News Cable Channel**") |>
  modify_caption("**_Fox News Consumption and Vote Choice_**")

svypew_vote |>
  select(camp20news_b_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_b_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~"**Please indicate whether each of the following is a source of political and election news for you: CNN**")|>
  modify_caption("**_CNN Consumption and Vote Choice_**")

svypew_vote |>
  select(camp20news_c_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_c_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~"**Please indicate whether each of the following is a source of political and election news for you: MSNBC**") |>
  modify_caption("**_MSNBC Consumption and Vote Choice_**")

svypew_vote |>
  select(camp20news_d_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_d_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~"**Please indicate whether each of the following is a source of political and election news for you: ABC, CBS, or NBC/ABC, CBS, or NBC national network TV**") |>
  modify_caption("**_ABC/CBS/NBC Consumption and Vote Choice_**")

svypew_vote |>
  select(camp20news_f_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_f_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~"**Please indicate whether each of the following is a source of political and election news for you: The New York Times**") |>
  modify_caption("**_New York Times Consumption and Vote Choice_**")

svypew_vote |>
  select(camp20news_h_w155, votegen_post_w159)|>
  tbl_svysummary(by = camp20news_h_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~"**Please indicate whether each of the following is a source of political and election news for you: Talk radio, such as Sean Hannity or Mark Levin/Conservative talk radio, such as Sean Hannity or Mark Levin**") |>
  modify_caption("**_Conservative Talk Radio Consumption and Vote Choice_**")


#############
# subset by those whose most common form of election news was podcasts

# looking across age groups
podcast_age <- svypew_vote |>
  filter(elect_most_w155 == "podcasts") |>
  select(votegen_post_w159, f_agecat) |>
  group_by(f_agecat, votegen_post_w159) |>
  # get proportion
  summarize(percent = survey_prop(vartype = NULL, na.rm = T)) |> 
  drop_na(votegen_post_w159, f_agecat)

# looking across age at vote choice
table8 <- ggplot(podcast_age, aes(x=f_agecat, y = percent, fill = votegen_post_w159)) +
  geom_col(position = "fill") +
  # change proportion scale into a percent
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Table 8: How Do Those Who Use Podcasts as an Election News Source Vote",
    caption = "Source: Pew Research Center’s American Trends Panel, Wave 155 & 159",
    x = "Age",
    y = "Percent",
    fill = "Vote")+ 
  # change theme and fill colors
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))+
  paletteer::scale_fill_paletteer_d("MetBrewer::Pissaro")

# looking across gender
podcast_gender <- svypew_vote |>
  filter(elect_most_w155 == "podcasts") |>
  select(votegen_post_w159, f_gender) |>
  group_by(f_gender, votegen_post_w159) |>
  summarize(percent = survey_prop(vartype = NULL, na.rm = T)) |> 
  drop_na(f_gender, votegen_post_w159)

table9 <- ggplot(podcast_gender, aes(x= f_gender, y = percent, fill = votegen_post_w159)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Table 9: How Do Those Who Use Podcasts as an Election News Source Vote",
    caption = "Source: Pew Research Center’s American Trends Panel, Wave 155 & 159",
    x = "Gender",
    y = "Percent",
    fill = "Vote")+ 
  # change theme and fill colors
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))+
  paletteer::scale_fill_paletteer_d("MetBrewer::Pissaro")



# looking across party lines
podcast_party <- svypew_vote |>
  filter(elect_most_w155 == "podcasts") |>
  select(votegen_post_w159, f_party_final_w155) |>
  group_by(f_party_final_w155, votegen_post_w159) |>
  summarize(percent = survey_prop(vartype = NULL, na.rm = T)) |> 
  drop_na(f_party_final_w155, votegen_post_w159)

table10 <- ggplot(podcast_party, aes(x=f_party_final_w155, y = percent, fill = votegen_post_w159)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Table 10: How Do Those Who Use Podcasts as an Election News Source Vote",
    caption = "Source: Pew Research Center’s American Trends Panel, Wave 155 & 159",
    x = "Party",
    y = "Percent",
    fill = "Vote")+ 
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))+
  paletteer::scale_fill_paletteer_d("MetBrewer::Pissaro")



# looking across race
podcast_race <- svypew_vote |>
  filter(elect_most_w155 == "podcasts") |>
  select(votegen_post_w159, f_racecmb) |>
  group_by(f_racecmb, votegen_post_w159) |>
  summarize(percent = survey_prop(vartype = NULL, na.rm = T)) |> 
  drop_na(f_racecmb, votegen_post_w159)


table11 <- ggplot(podcast_race, aes(x=f_racecmb, y = percent, fill = votegen_post_w159)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Table 11: How Do Those Who Use Podcasts as an Election News Source Vote",
    caption = "Source: Pew Research Center’s American Trends Panel, Wave 155 & 159",
    x = "Racial Identity",
    y = "Percent",
    fill = "Vote")+ 
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))+
  paletteer::scale_fill_paletteer_d("MetBrewer::Pissaro")


#############


# filter by men and they the 18-29 year old age category to look at gen z men
# do these men stand out as a group that was worth focusing on during election

# create appropriate subsets for each set of weights
genzmen_vote <- svypew_vote |>
  filter(f_gender == "a man",
         f_agecat == "18-29")

genzmen_155 <- svypew_155 |>
  filter(f_gender == "a man",
         f_agecat == "18-29")

genzmen_159 <- svypew_159 |>
  filter(f_gender == "a man",
         f_agecat == "18-29")


# how did gen z men vote?
# select var for vote choice
table12 <- genzmen_vote|>
  select(votegen_post_w159)|>
  tbl_svysummary(
    label = list(votegen_post_w159 = "Vote in the 2024 Presidential Election"),
  ) |>
  #add source and caption
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 159") |>
  modify_caption("***Table 12:  Vote of 18-29 Year Old Men in the 2024 Presidential Election***")


# how closely do gen z men follow the news
table13 <- genzmen_155|>
  select(campnii_w155)|>
  tbl_svysummary(
    label = list(campnii_w155 = "How closely have 18-29 year old men been following news about candidates for the 2024 presidential election?"),
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155") |>
  modify_caption("***Table 13: How Closely Do 18-29 Year Old Men Follow News About Candidates ***")

# satisfaction with the us
table14 <- genzmen_159|>
  select(satis_w159)|>
  tbl_svysummary(
    label = list(satis_w159 = "Are 18-29 year old men satisfied with the state of the US?"),
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 159") |>
  modify_caption("***Table 14: Satisfaction with the State of the US***")


# create table for represent for each party, formatted the same way
genzmen_dem_repr <- genzmen_159|>
  select(reprsntdem_w159)|>
  tbl_svysummary(
    label = list(reprsntdem_w159 = "How well does the Democratic Party represent the interests of people like you?"),
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 159")

genzmen_rep_repr <- genzmen_159|>
  select(reprsntrep_w159)|>
  tbl_svysummary(
    label = list(reprsntrep_w159 = "How well does the Republican Party represent the interests of people like you?"),
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 159")

# stack the tables created so we can directly compare representativeness 
table15 <- tbl_stack(
  list(genzmen_dem_repr, genzmen_rep_repr)
) |>
  modify_caption("***Table: 15: How Well Does Each Party Represent the Interests of Gen Z Men***")


# compare the levels of trust in media against the way men voted
# use this framing bc can compare against our tables for full sample

# for mainstream
table16 <- genzmen_vote |>
  select(group_trust_a_w155,votegen_post_w159) |>
  tbl_svysummary(by = group_trust_a_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Election")
  )|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159")|>
  modify_spanning_header(all_stat_cols() ~ "**How much, if at all, do you trust the information you get from national news organizations?**")|>
  modify_caption("***Table 16: 18-29 Year Old Men's Vote Choice by Trust in Mainstream Media ***")

# for social media
table17 <- genzmen_vote |>
  select(group_trust_d_w155,votegen_post_w159) |>
  tbl_svysummary(by = group_trust_d_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Election")
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**How much, if at all, do you trust the information you get from social media sites, such as Facebook, X (formerly Twitter), or YouTube?**")|>
  modify_caption("***Table 17: 18-29 Year Old Men's Vote Choice by Trust in Social Media***")


# how do gen z men get political and election news?
table18 <- genzmen_155|>
  select(elect_most_w155)|>
  tbl_svysummary(
    label = list(elect_most_w155 = "What is the most common way 18-29 year old men get political and election news?"),
  ) |>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155")

# compare methods of getting news against vote choice
# use same formatting as the full sample
table19 <- genzmen_vote |>
  select(elect_most_w155, votegen_post_w159)|>
  tbl_svysummary(by = elect_most_w155,
                 label = list(votegen_post_w159 = "Vote in the 2024 Election"))|>
  modify_source_note("Source: Pew Research Center’s American Trends Panel, Wave 155 & 159") |>
  modify_spanning_header(all_stat_cols() ~ "**What is the most common way you get political and election news?**")|>
  modify_caption("***Table 19: How Did 18-29 Year Old Men Vote Based on How They Get Political and Election News***")
       







