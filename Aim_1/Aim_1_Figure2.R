# Aim 1: Systematic review - Data visualization
# Clara Bolster-Foucault - PhD Thesis


# Environment setup -------------------------------------------------------

#Load packages
library(tidyverse)
library(ggpubr)

#Set working directory
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

#Define shape mapping
shape_mapping <- c('OR' = 16, 'HR' = 15, 'RR' = 18) # Filled circle, filled square, filled diamond



# PLACE OF RESIDENCE ------------------------------------------------------
#Import data
place <- read.csv("data/Place.csv")

# Create a sorting variable
# 'None' in Strata indicates unstratified, represented by a higher sorting number (appears later)
place$SortVar <- ifelse(place$Strata == "None", 2, 1)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
place$AuthorStrata <- with(place, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))

place <- place %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Define breaks for the sample size categories including the exact points of 10k and 100k
place$SsizeCat <- cut(place$Ssize,
                      breaks = c(-Inf, 5000, 10000, 100000, Inf),
                      labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

#Plot
a <- ggplot(place, aes(x = Estimate, y = fct_rev(AuthorStrata),
                        colour = Intersectionality,
                        shape = Type)) +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(place, is.na(CI.low)),
            aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1, vjust = -0.05, size = 5, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Place of Residence", subtitle = "Likelihood of aging in place among rural compared to urban residents",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") + 
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
a + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Place of residence.pdf", plot = a, device = "pdf", width = 9, height = 4, units = "in")




# RACE --------------------------------------------------------------------
#Import data
race <- read.csv("data/Race.csv")

# Create a sorting variable
# 'None' in Strata indicates unstratified, represented by a higher sorting number (appears later)
race$SortVar <- ifelse(race$Strata == "None", 1, 2)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
race$AuthorStrata <- with(race, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
race <- race %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Convert Group to a factor with specified order for facet wrap
race$Group <- factor(race$Group, levels = c("Black", "Hispanic", "Asian", "Other"))

# Define breaks for the sample size categories including the exact points of 10k and 100k
race$SsizeCat <- cut(race$Ssize,
                     breaks = c(-Inf, 5000, 10000, 100000, Inf),
                     labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

# Create indicator for estimates that fall outside of bounds
race$OutofBounds <- (!is.na(race$Estimate) & race$Estimate > 3.5) | (!is.na(race$CI.high) & race$CI.high > 3.6)


#Plot
b <- ggplot(race, aes(x = Estimate, y = fct_rev(AuthorStrata),
                        colour = Intersectionality,
                        shape = Type)) +
  facet_grid(rows = vars(Group), scales = "free", space = "free", switch = "y") +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(race, is.na(CI.low)),
            aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1, vjust = -0.05, size = 5, color = "gray50") +
  geom_segment(data = subset(race, OutofBounds),
               aes(xend = 3.66, yend = fct_rev(AuthorStrata)), x = 3.5-0.1, 
               arrow = arrow(length = unit(0.2, "cm"), type = "open"), alpha = 0.6, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Race & Ethnicity", subtitle = "Likelihood of aging in place among racial & ethnic minorities compared to white older adults",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") +
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
b + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Race.pdf", plot = b, device = "pdf", width = 9, height = 16, units = "in")




# OCCUPATION --------------------------------------------------------------
#Import data
occupation <- read.csv("data/Occupation.csv")

# Define breaks for the sample size categories including the exact points of 10k and 100k
occupation$SsizeCat <- cut(occupation$Ssize,
                           breaks = c(-Inf, 5000, 10000, 100000, Inf),
                           labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

#Plot
c <- ggplot(occupation, aes(x = Estimate, y = fct_rev(Author),
                        colour = Intersectionality,
                        shape = Type)) +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.2, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study",
       title = "Occupation", subtitle = "Likelihood of aging in place among manual compared to non-manual workers",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") + 
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
c + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Occupation.pdf", plot = c, device = "pdf", width = 9, height = 2.5, units = "in")



# GENDER ------------------------------------------------------------------
#Import data
gender <- read.csv("data/Gender.csv")

# Create a sorting variable
# 'None' in Strata indicates unstratified, represented by a higher sorting number (appears later)
gender$SortVar <- ifelse(gender$Strata == "None", 2, 1)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
gender$AuthorStrata <- with(gender, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
gender <- gender %>%
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Define breaks for the sample size categories including the exact points of 10k and 100k
gender$SsizeCat <- cut(gender$Ssize,
                       breaks = c(-Inf, 5000, 10000, 100000, Inf),
                       labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

#Plot
d <- ggplot(gender, aes(x = Estimate, y = fct_rev(AuthorStrata),
                   colour = Intersectionality,
                   shape = Type)) +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") + 
  geom_text(data = subset(gender, is.na(CI.low)),
            aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1, vjust = -0.05, size = 5, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Gender", subtitle = "Likelihood of aging in place among women compared to men",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") + 
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
d + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Gender.pdf", plot = d, device = "pdf", width = 9, height = 9, units = "in")



# EDUCATION ---------------------------------------------------------------
#Import data
education <- read.csv("data/Education.csv")

# Create a sorting variable
education$SortVar <- ifelse(education$Strata == "None", 1, 2)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
education$AuthorStrata <- with(education, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
education <- education %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Define breaks for the sample size categories including the exact points of 10k and 100k
education$SsizeCat <- cut(education$Ssize,
                          breaks = c(-Inf, 5000, 10000, 100000, Inf),
                          labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

#Plot
e <- ggplot(education, aes(x = Estimate, y = fct_rev(AuthorStrata),
                        colour = Intersectionality,
                        shape = Type)) +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(education, is.na(CI.low)),
            aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1, vjust = -0.05, size = 5, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Education", subtitle = "Likelihood of aging in place among those with more education compared to less education",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") + 
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
e + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Education.pdf", plot = e, device = "pdf", width = 9, height = 7, units = "in")




# SOCIOECONOMIC POSITION --------------------------------------------------
#Import data
SEP <- read.csv("data/SEP.csv")

# Create a sorting variable
SEP$SortVar <- ifelse(SEP$Strata == "None", 1, 2)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
SEP$AuthorStrata <- with(SEP, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
SEP <- SEP %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Convert Group to a factor with specified order for facet wrap
SEP$Group <- factor(SEP$Group, levels = c("Income", "Wealth", "Home ownership", "Medicaid"))

# Define breaks for the sample size categories including the exact points of 10k and 100k
SEP$SsizeCat <- cut(SEP$Ssize,
                    breaks = c(-Inf, 5000, 10000, 100000, Inf),
                    labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

# Create indicator for estimates that fall outside of bounds
SEP$OutofBounds <- (!is.na(SEP$Estimate) & SEP$Estimate > 3.5) | (!is.na(SEP$CI.high) & SEP$CI.high > 3.5)

#Plot
f <- ggplot(SEP, aes(x = Estimate, y = fct_rev(AuthorStrata),
                      colour = Intersectionality,
                      shape = Type)) +
  facet_grid(rows = vars(Group), scales = "free", space = "free", switch = "y") +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(SEP, is.na(CI.low)),
               aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1.25, vjust = 0.25, size = 5, color = "gray50") +
  geom_segment(data = subset(SEP, OutofBounds),
               aes(xend = 3.66, yend = fct_rev(AuthorStrata)), x = 3.5-0.1, 
               arrow = arrow(length = unit(0.2, "cm"), type = "open"), alpha = 0.6, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Socioeconomic Position", subtitle = "Likelihood of aging in place among those with higher compared to lower SEP",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") +
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
f + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("SEP.pdf", plot = f, device = "pdf", width = 9, height = 13, units = "in")





# SOCIAL RESOURCES --------------------------------------------------------

#Import data
social <- read.csv("data/Social.csv")

# Create a sorting variable
social$SortVar <- ifelse(social$Strata == "None", 1, 2)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
social$AuthorStrata <- with(social, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
social <- social %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Convert Group to a factor with specified order for facet wrap
social$Group <- factor(social$Group, levels = c("Married", "Living alone", "Children", "Household size"))

# Define breaks for the sample size categories including the exact points of 10k and 100k
social$SsizeCat <- cut(social$Ssize,
                       breaks = c(-Inf, 5000, 10000, 100000, Inf),
                       labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

# Create indicator for estimates that fall outside of bounds
social$OutofBounds <- (!is.na(social$Estimate) & social$Estimate > 3.5) | (!is.na(social$CI.high) & social$CI.high > 3.6)

#Plot
g <- ggplot(social, aes(x = Estimate, y = fct_rev(AuthorStrata),
                     colour = Intersectionality,
                     shape = Type)) +
  facet_grid(rows = vars(Group), scales = "free", space = "free", switch = "y") +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(social, is.na(CI.low)),
               aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1.25, vjust = 0.25, size = 5, color = "gray50") +
  geom_segment(data = subset(social, OutofBounds),
               aes(xend = 3.66, yend = fct_rev(AuthorStrata)), x = 3.5-0.1, 
               arrow = arrow(length = unit(0.2, "cm"), type = "open"), alpha = 0.6, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Social Resources", subtitle = "Likelihood of aging in place among those with greater compared to fewer social resources",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") +
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
g + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Social.pdf", plot = g, device = "pdf", width = 9, height = 16, units = "in")





# OTHER -------------------------------------------------------------------
#Import data
immigrant <- read.csv("data/Immigrant.csv")

# Create a sorting variable
immigrant$SortVar <- ifelse(immigrant$Strata == "None", 1, 2)

# Combine Author and Strata into one variable and adjust the factor levels based on sorting
immigrant$AuthorStrata <- with(immigrant, ifelse(Strata == "None", Author, paste(Author, sprintf("(%s)", Strata))))
immigrant <- immigrant %>% 
  arrange(Subgroup, SortVar, AuthorStrata) %>%
  mutate(AuthorStrata = factor(AuthorStrata, levels = unique(AuthorStrata)))

# Define breaks for the sample size categories including the exact points of 10k and 100k
immigrant$SsizeCat <- cut(immigrant$Ssize,
                          breaks = c(-Inf, 5000, 10000, 100000, Inf),
                          labels = c("≤5k", "5-10k", "10-100k", "≥100k"))

# Create indicator for estimates that fall outside of bounds
immigrant$OutofBounds <- !is.na(immigrant$Estimate) & immigrant$Estimate > 3.5

#Plot
h <- ggplot(immigrant, aes(x = Estimate, y = fct_rev(AuthorStrata),
                        colour = Intersectionality,
                        shape = Type)) +
  geom_point(aes(size = SsizeCat), alpha = 0.8) +
  scale_shape_manual(values = shape_mapping) +
  geom_errorbarh(aes(xmax = CI.high, xmin = CI.low), linewidth = 0.5, height = 0.5, alpha = 0.8) +
  geom_vline(aes(xintercept = 1), linewidth = 0.25, alpha = 0.6, linetype = "dashed") +
  geom_text(data = subset(immigrant, is.na(CI.low)),
               aes(label = ifelse(Psig == "Yes", "*", "º")), hjust = -1.25, vjust = 0.25, size = 5, color = "gray50") +
  geom_segment(data = subset(immigrant, OutofBounds),
               aes(xend = 3.66, yend = fct_rev(AuthorStrata)), x = 3.5-0.1, 
               arrow = arrow(length = unit(0.2, "cm"), type = "open"), alpha = 0.6, color = "gray50") +
  theme_minimal() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.4),
        axis.line.y = element_line(color = "black", linewidth = 0.4),
        legend.position = "right") +
  labs(x = "Odds/Hazard/Rate Ratio (95% CI)", y = "Study (Subgroup, if applicable)",
       title = "Immigrant status", subtitle = "Likelihood of aging in place among immigrants compared to native-born",
       colour = "Intersectional approach", size = "Sample size", shape = "Effect measure") + 
  coord_cartesian(xlim = c(0.2,3.5))

# Adjust legend order
h + guides(
  color = guide_legend(order = 1),
  shape = guide_legend(order = 2),
  size = guide_legend(order = 3))

ggsave("Immigrant.pdf", plot = h, device = "pdf", width = 9, height = 3.5, units = "in")


