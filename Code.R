##MB3190 Computer Workshop #1

# Setup=========================================================================
setwd("/Users/loganstory/Desktop/JCU/MB3190/Practical Report")
library(ggplot2) #plotting
library(tidyverse) #data wrangling
library(dplyr) #wrangling
library(patchwork) #plot combining
library(ggthemes) #plot aes

# Figure 1/2 Data import, pivoting================================================
#impounded reef crest csv
impounded <- read.csv("impounded.csv")

#pivoting longer
impounded <- impounded %>% 
  pivot_longer(!Species, names_to = "Year", values_to = "Cover") %>%
  mutate(Site = "Impounded") %>%
  mutate(Year = str_remove(Year, "^X"),
         Year = as.numeric(Year)) 

class(impounded$Year) #should read as numeric

#drained reef crest
drained <- read.csv("draining.csv")

#pivoting longer
drained <- drained %>%
  pivot_longer(!Species, names_to = "Year", values_to = "Cover") %>%
  mutate(Site = "Draining") %>%
  mutate(Year = str_remove(Year, "^X"),
         Year = as.numeric(Year))  

class(drained$Year) 






# Hard coral cover plots by reef type===========================================
#impounded reef plot
impounded_hard_p1 <- impounded %>%
  filter(!Species %in% c("Turf algae and CCA", "Soft corals", "Hard coral cover")) %>%
  ggplot(aes(x = Year, y = Cover, colour = Species)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ Species) +
  coord_cartesian(ylim = c(0, 0.2)) +
  geom_vline(xintercept = 22, colour = "red") +
  theme_classic() +
  theme(axis.title.x = element_blank(), axis.title.y = element_blank()) 
impounded_hard_p1

#drained reef plot
drained_hard_p1 <- drained %>%
  filter(!Species %in% c("Turf algae and CCA", "Soft corals", "Hard coral cover")) %>%
  ggplot(aes(x = Year, y = Cover, colour = Species)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ Species) +
  coord_cartesian(ylim = c(0, 0.2)) +
  geom_vline(xintercept = 20, colour = "red") +
  theme_classic() +
  theme(axis.title.x = element_blank(), axis.title.y = element_blank())
drained_hard_p1

#combined via patchwork
combined_test <- impounded_hard_p1 + drained_hard_p1
combined_test






# Combined hard cover plots for report==========================================
#merge impounded and drained for plotting
combined_dataset <- full_join(impounded, drained, 
                              by = c("Species", "Year", "Cover", "Site")) 

#plot version 1
combined_dataset %>%
  filter(!Species %in% c("Turf algae and CCA", "Soft corals", 
                         "Hard coral cover", "Macroalgae")) %>%
  ggplot(aes(x = Year, y = Cover)) +
  geom_line(aes(colour = Site)) +
  geom_point(aes(shape = Site)) +
  facet_wrap(~ Species) +
  coord_cartesian(ylim = c(0, 0.2)) +
  geom_vline(xintercept = 20, colour = "red", 
             linetype = "dashed", show.legend = TRUE) +
  geom_vline(xintercept = 22, colour = "blue", 
             linetype = "dashed", show.legend = TRUE) +
  scale_colour_manual(values = c("red", "blue")) +
  theme_bw() +
  theme(axis.title.x = element_blank(), axis.title.y = element_blank(),
        legend.title = element_text(face = "bold"),
        text = element_text(family = "Times New Roman"))

#improved plot with vline annotation in legend
vlines <- data.frame(Climax_year = c("Year 20", "Year 22"),
                     xintercept = c(20, 22),
                     colour = c("blue", "red"))

#plot version 2
combined_dataset %>%
  filter(!Species %in% c("Turf algae and CCA", "Soft corals", 
                         "Hard coral cover", "Macroalgae")) %>%
  ggplot(aes(x = Year, y = Cover)) +
  geom_line(aes(colour = Site)) +
  geom_point(aes(shape = Site)) +
  facet_wrap(~ Species) +
  coord_cartesian(ylim = c(0, 0.2)) +
  geom_vline(data = vlines, aes(xintercept = xintercept, colour = Climax_year),
             linetype = "dashed", show.legend = TRUE) +
  scale_colour_manual(values = c("Impounded" = "blue",
                                 "Draining" = "red",
                                 "Year 20" = "red",
                                 "Year 22" = "blue"),
                      breaks = c("Year 20", "Year 22"),
                      name = "Climax Community") +
  theme_bw() +
  labs(title = "Matrix Projections of Scleractinian Coral Cover",
       subtitle = "According to reef habitat type") +
  xlab("Year") +
  ylab("Proportion Coral Cover") +
  theme(text = element_text(family = "Times New Roman"),
        legend.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(face = "italic"),
        axis.title.x = element_text(face = "bold"),
        axis.title.y = element_text(face = "bold"))







# Climax community bar plot(s)===================================================
#subset to climax community year (impounded = 22)
impounded_subset <- impounded %>%
  filter(Year == 22, 
         !Species %in% c("Turf algae and CCA", 
                         "Soft corals", 
                         "Hard coral cover",
                         "Macroalgae")) %>%
  mutate(Site = "Impounded") #label reef type

#subset to climax community year (drained = 20)
drained_subset <- drained %>%
  filter(Year == 20, 
         !Species %in% c("Turf algae and CCA", 
                         "Soft corals", 
                         "Hard coral cover",
                         "Macroalgae")) %>%
  mutate(Site = "Drained")

#combine subsets
combined_subsets <- bind_rows(impounded_subset, drained_subset)

#barplot
ggplot(combined_subsets, 
       aes(x = Species, y = Cover, fill = Site)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("tomato", "steelblue")) +
  theme_bw() +
  labs(title = "Scleractinian Coral Composition at Equilibrium",
       subtitle = "Climax communities in year 20 and 22") +
  xlab("Taxa") +
  ylab("Proportion Coral Cover") + 
  theme(text = element_text(family = "Times New Roman"),
        axis.text.x = element_text(face = "italic", angle = 35, hjust = 1),
        axis.title.y = element_text(face = "bold"),
        axis.title.x = element_text(face = "bold"),
        legend.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(face = "italic"))






# Competition (win/loss) plots==================================================
#reading in impounded competition values
impounded_competition <- read.csv("impounded_competition.csv")

#reading in drained reef competition values
drained_competition <- read.csv("drained_competition.csv")

#Convert impounded to long format
impounded_competition <- impounded_competition %>%
  pivot_longer(cols = c(Win, Loss), names_to = "Outcome", values_to = "Value")

#Impounded diverging barplot
impounded_diverge <- ggplot(impounded_competition, aes(x = Species, y = Value, fill = Outcome)) +
  geom_bar(stat = "identity", position = "identity") +
  scale_fill_manual(values = c("Win" = "lightgreen", "Loss" = "steelblue")) +
  labs(y = "Proportion", 
       x = "Species", 
       fill = "Outcome",
       title = "Competition for Cover by Corals",
       subtitle = "a) Impounded reef crest") +
  theme_bw() +
  theme(text = element_text(family = "Times New Roman"),
        axis.text.x = element_text(face = "italic", angle = 35, hjust = 1),
        axis.title.y = element_text(face = "bold"),
        axis.title.x = element_text("blank"),
        legend.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(face = "italic"))
impounded_diverge

#Convert drained to long format
drained_competition <- drained_competition %>%
  pivot_longer(cols = c(Win, Loss), names_to = "Outcome", values_to = "Value")

drained_diverge <- ggplot(drained_competition, aes(x = Species, y = Value, fill = Outcome)) +
  geom_bar(stat = "identity", position = "identity") +
  scale_fill_manual(values = c("Win" = "lightgreen", "Loss" = "steelblue")) +
  labs(y = "Proportion", 
       x = "Taxa", 
       fill = "Outcome",
       subtitle = "b) Draining reef crest") +
  theme_bw() +
  theme(text = element_text(family = "Times New Roman"),
        axis.text.x = element_text(face = "italic", angle = 35, hjust = 1),
        axis.title.y = element_text(face = "bold"),
        axis.title.x = element_text(face = "bold"),
        legend.title = element_text(face = "bold"),
        plot.subtitle = element_text(face = "italic"))
drained_diverge

#patchwork plots
combined_diverge <- impounded_diverge /
  drained_diverge #vertical patchwork
combined_diverge






# Plots of Turf CCA and hard coral cover========================================
#merging
combined_dataset <- full_join(impounded, drained, 
                              by = c("Species", "Year", "Cover", "Site")) 

#plot version 1
combined_dataset %>%
  filter(Species %in% c("Turf algae and CCA", 
                         "Hard coral cover")) %>%
  ggplot(aes(x = Year, y = Cover, group = interaction(Site, Species))) +
  geom_line(aes(colour = Species)) +
  geom_point(aes(shape = Site)) +
  scale_colour_manual(values = c("steelblue", "tomato")) +
  theme_bw() +
  labs(title = "Matrix Projections of Turf Algae and Hard Coral Cover",
       subtitle = "By reef habitat type",
       x = "Year",
       y = "Proportion Cover") +
  theme(text = element_text(family = "Times New Roman"),
        axis.title.y = element_text(face = "bold"),
        axis.title.x = element_text(face = "bold"),
        legend.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(face = "italic"))















