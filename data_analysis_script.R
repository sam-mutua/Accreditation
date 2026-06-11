# loading the libraries

library(tidyverse) # data manipulation

library(janitor) # cleaning column names

library(plotly) # plots

library(readxl) # importing excel files

library(ggthemes) # for theme setting

library(scales) # percentages scaling

library(ggpubr) # ggdonut chart

# reading in the data

data <- read_excel("MCK_data_latest.xlsx")

View(data)


# clean column names

data <- data %>% 
  clean_names()

# defining the colors

colo <- c("#00008B","#ff0000","#FFBF00","black")


# omit respondents with no consent

newdata <- filter(data, x1_do_you_consent_to_participate_in_the_survey == "Yes")


# journalist category

Jour_category <- select(newdata, x2_kindly_indicate_your_journalist_category) %>% 
  tabyl(x2_kindly_indicate_your_journalist_category) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

Frequency_Perce <- ggplot(Jour_category,aes(x = reorder(x2_kindly_indicate_your_journalist_category,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ", title = "Journalist Category")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01)+coord_flip()
Frequency_Perce


# gender of respondent

gender <- select(newdata, x3_indicate_your_gender) %>% 
  pull(x3_indicate_your_gender) %>% 
  na.omit() %>% 
  fct_count(prop = TRUE) %>% 
  mutate(p = round(p*100,1)) %>% 
  rename(Gender = f, percent = p) 

gender <- ggplot(gender, 
       aes(x = "", y = percent, fill = Gender)) +
  geom_bar(stat = "identity") +
  labs(title = "Gender", fill = "")+
  geom_text(aes(label = round(percent,1)),
            position = position_stack(vjust = 0.5), color = "white") +
  coord_polar("y") +
  theme_void() + 
  scale_fill_manual(values=c("#00008B", 
                             "#ff0000", 
                             "#FFBF00" 
                             )) 

p <- ggdonutchart(gender,"percent", label = "percent", fill = "Gender", color = "white",
                  palette = c("#00008B","#ff0000","#FFBF00"), legend = "right")

ggpar(p, legend = "right", ticks = FALSE)


# length of service in media house

len_service <- select(newdata, x4_for_how_long_have_you_worked_in_the_media_industry) %>% 
  tabyl(x4_for_how_long_have_you_worked_in_the_media_industry) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_leng <- ggplot(len_service,aes(x = reorder(x4_for_how_long_have_you_worked_in_the_media_industry,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "", title = "Length of Service")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_leng


# highest education level

newdata <- newdata %>% 
  mutate(x5_what_is_your_highest_education_level = ifelse(x5_what_is_your_highest_education_level=="Certificate", "Certificate", ifelse(x5_what_is_your_highest_education_level=="Diploma", "Diploma", ifelse(x5_what_is_your_highest_education_level=="Secondary", "Secondary", ifelse(x5_what_is_your_highest_education_level=="Postgraduate", "Postgraduate", "Undergraduate")))))


educ_level <- select(newdata, x5_what_is_your_highest_education_level) %>% 
  tabyl(x5_what_is_your_highest_education_level) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_educ <- ggplot(educ_level,aes(x = reorder(x5_what_is_your_highest_education_level,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#ff0000")+
  theme_minimal()+
  labs(x = "", y = "", title = "Education Level")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_educ



# age category

age_cat <- select(newdata, x6_what_is_your_age_category) %>% 
  tabyl(x6_what_is_your_age_category) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_age <- ggplot(age_cat,aes(x = reorder(x6_what_is_your_age_category,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#ff0000")+
  theme_minimal()+
  labs(x = " ", y = "", title = "Age Category")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_age


# organization

org_work <- select(newdata, x8_which_organization_do_you_work_for) %>% 
  tabyl(x8_which_organization_do_you_work_for) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_org <- ggplot(org_work ,aes(x = reorder(x8_which_organization_do_you_work_for,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "", title = "Organization")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_org

library(gridExtra)

grid.arrange(Frequency_Perce,gender, ncol = 2)

grid.arrange(freq_leng, freq_educ, ncol = 2)

grid.arrange(freq_age, freq_org, ncol = 2)

# last time accredited


acrre_time <- select(newdata, x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya) %>% 
  tabyl(x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_time <- ggplot(acrre_time,aes(x = reorder(x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya,-percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "Last Accredited", y = "Percentage(%)")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,1),"%"), y = percent), position=position_dodge(width=0.5), size = 2.5,vjust=-0.50) #+ coord_flip()
freq_time

# accreditation vs category

accre_cat <- select(newdata, x2_kindly_indicate_your_journalist_category, x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya) %>%
  group_by(x2_kindly_indicate_your_journalist_category, x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya) %>%
  summarise(count = n()) %>%
  na.omit() %>% 
  group_by(x2_kindly_indicate_your_journalist_category) %>% 
  mutate(percentage = count / sum(count) * 100) %>% 
  ggplot(aes(x = x2_kindly_indicate_your_journalist_category, fill = x10_when_was_the_last_time_you_were_accredited_by_the_media_council_of_kenya, y = percentage))+
  geom_bar(stat = "identity", position = "dodge", width = 0.3)+
  labs(x = "Journalist Category", y = "Percentage", fill = "Last Accredited") +
  theme_minimal()+
  scale_fill_manual(values = colo)+
  theme(legend.position = "right")+
  theme(axis.text.x = element_text(angle = 45, hjust=1))+
  geom_text(aes(label = paste0(round(percentage,1),"%"), y = percentage), position=position_dodge(width=0.5), size = 2.5,vjust=-0.25)
accre_cat


# major reason

major_reason <- select(newdata, x11_what_was_the_major_reason_you_sought_media_accreditation) %>% 
  tabyl(x11_what_was_the_major_reason_you_sought_media_accreditation) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_reason <- ggplot(major_reason,aes(x = reorder(x11_what_was_the_major_reason_you_sought_media_accreditation,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,1),"%"), y = percent), position=position_dodge(width=0.5), size = 2.0,hjust=-0.01) + coord_flip()
freq_reason


# reason for not being accredited

reason_data <- read.csv("reasons.csv")

freq_rea_nr <- ggplot(reason_data,aes(x = reorder(reason,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_rea_nr

# importance of accreditation to journalists

impor_acc <- select(newdata, x16_how_important_do_you_believe_media_accreditation_is_to_you) %>% 
  tabyl(x16_how_important_do_you_believe_media_accreditation_is_to_you) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_impo <- ggplot(impor_acc,aes(x = reorder(x16_how_important_do_you_believe_media_accreditation_is_to_you,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_impo


# current state

current_state <- select(newdata, x18_how_would_you_describe_the_current_state_of_media_accreditation_in_the_digital_era) %>% 
  tabyl(x18_how_would_you_describe_the_current_state_of_media_accreditation_in_the_digital_era) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_curr <- ggplot(current_state,aes(x = reorder(x18_how_would_you_describe_the_current_state_of_media_accreditation_in_the_digital_era,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "Percentage(%)")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,1),"%"), y = percent), position=position_dodge(width=0.2), size = 2.5,vjust=-0.5) #+ coord_flip()
freq_curr


# adherence to media standards

effect_standards <- select(newdata, x20_do_you_believe_that_digital_platforms_have_facilitated_or_hindered_the_adherence_to_media_standards) %>% 
  tabyl(x20_do_you_believe_that_digital_platforms_have_facilitated_or_hindered_the_adherence_to_media_standards) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_effects <- ggplot(effect_standards,aes(x = reorder(x20_do_you_believe_that_digital_platforms_have_facilitated_or_hindered_the_adherence_to_media_standards, -percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "Percentage(%)")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,1),"%"), y = percent), position=position_dodge(width=0.2), size = 2.5,vjust=-0.5) #+ coord_flip()
freq_effects


# role of accreditation 

role_data <- read.csv("role.csv")

freq_role <- ggplot(role_data,aes(x = reorder(role,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_role


# challenge media accreditation

c1_data <- read.csv("c1.csv")

freq_c1 <- ggplot(c1_data,aes(x = reorder(challenge,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_c1


# challenge media standards

c2_data <- read.csv("c2.csv")

freq_c2 <- ggplot(c2_data,aes(x = reorder(challenge,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_c2

# digital disruption effect on practices to media accreditation

d1_data <- read.csv("d1.csv")

freq_d1 <- ggplot(d1_data,aes(x = reorder(effect,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_d1


# digital disruption effect on practices to media standards

d2_data <- read.csv("d2.csv")

freq_d2 <- ggplot(d2_data,aes(x = reorder(effect,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_d2

# key challenge posed by media accreditation

key_chall <- select(newdata, x26_what_is_the_key_challenge_posed_by_digital_disruption_in_the_context_of_media_accreditation) %>% 
  tabyl(x26_what_is_the_key_challenge_posed_by_digital_disruption_in_the_context_of_media_accreditation) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_chall <- ggplot(key_chall ,aes(x = reorder(x26_what_is_the_key_challenge_posed_by_digital_disruption_in_the_context_of_media_accreditation, percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.2), size = 2.5,hjust=-0.01) + coord_flip()
freq_chall


# opportunities digital disruption provide for improving media standards

h1_data <- read.csv("h1.csv")

freq_h1 <- ggplot(h1_data,aes(x = reorder(opportunity,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_h1


## x29

e1_data <- read.csv("eff.csv")

freq_e1 <- ggplot(e1_data,aes(x = reorder(effect,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_e1

# influence of digital disruption on uptake of media accreditation

influ_dig <- select(newdata, x28_how_has_the_digital_disruption_influenced_the_uptake_of_media_accreditation_in_kenya) %>% 
  tabyl(x28_how_has_the_digital_disruption_influenced_the_uptake_of_media_accreditation_in_kenya) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_inf <- ggplot(influ_dig ,aes(x = reorder(x28_how_has_the_digital_disruption_influenced_the_uptake_of_media_accreditation_in_kenya,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.2), size = 2.5,hjust=-0.01) + coord_flip()
freq_inf


# accreditation place of content producers

cont_pla <- select(newdata, x30_do_the_existing_accreditation_requirements_and_the_media_standards_accommodate_digital_media_and_independent_content_producers) %>% 
  tabyl(x30_do_the_existing_accreditation_requirements_and_the_media_standards_accommodate_digital_media_and_independent_content_producers) %>% 
  mutate(percent = round((percent*100),1)) %>% 
  na.omit()

freq_cont <- ggplot(cont_pla,aes(x = reorder(x30_do_the_existing_accreditation_requirements_and_the_media_standards_accommodate_digital_media_and_independent_content_producers,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0),"%"), y = percent), position=position_dodge(width=0.2), size = 2.5,hjust=-0.01) + coord_flip()
freq_cont


# collaboration

coll_pla <- select(newdata, x34_how_would_you_rate_the_collaboration_between_national_government_and_the_media_council_of_kenya_in_ensuring_compliance_with_accreditation_and_media_standards) %>% 
  tabyl(x34_how_would_you_rate_the_collaboration_between_national_government_and_the_media_council_of_kenya_in_ensuring_compliance_with_accreditation_and_media_standards) %>% 
  mutate(valid_percent = round((valid_percent*100),1)) %>% 
  na.omit()

freq_coll <- ggplot(coll_pla,aes(x = reorder(x34_how_would_you_rate_the_collaboration_between_national_government_and_the_media_council_of_kenya_in_ensuring_compliance_with_accreditation_and_media_standards,valid_percent), y = valid_percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = "", y = "")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(valid_percent,0),"%"), y = valid_percent), position=position_dodge(width=0.2), size = 2.5,hjust=-0.01) + coord_flip()
freq_coll


# x31

adapt_data <- read.csv("adapt.csv")

freq_adapt <- ggplot(adapt_data,aes(x = reorder(adapt,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_adapt


# x32

impact_data <- read.csv("impact.csv")

freq_impact <- ggplot(impact_data,aes(x = reorder(impact,percent), y = percent))+
  geom_bar(stat = "identity",position = "dodge", width = 0.3, show.legend = FALSE, fill = "#00008B")+
  theme_minimal()+
  labs(x = " ", y = " ")+
  theme(legend.position = "right")+
  geom_text(aes(label = paste0(round(percent,0), "%"), y = percent), position=position_dodge(width=0.5), size = 2.5,hjust=-0.01) + coord_flip()
freq_impact



