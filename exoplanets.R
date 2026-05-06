.rs.restartR()

install.packages("pak")
pak::pak("devtools")
pak::pak("tidyverse")

# Install devtools if you don't have it
if (!require("devtools")) install.packages("devtools")

# Install the exoplanets package
devtools::install_github("tylurp/exoplanets") # old method, soon to be deprecated
pak::pak("tylurp/exoplanets")#new and preferred method to use

library(exoplanets)
library(tidyverse)

# Fetch the main 'pscomppars' table (Planetary Systems Composite Parameters)
# This table is pre-cleaned by NASA scientists
exo_data <- exoplanets(table = "pscomppars")

library(tidyverse)

# Selecting core features and renaming for sanity
exo_clean <- exo_data %>%
  select(
    name = pl_name,
    period = pl_orbper,      # Orbital period (days)
    radius = pl_rade,        # Radius in Earth Radii
    mass = pl_bmasse,       # Mass in Earth Masses
    temp = pl_eqt           # Equilibrium Temp (Kelvin)
  ) %>%
  filter(!is.na(mass) & !is.na(radius)) # Remove planets missing key data

# In planetary science, mass and radius don't follow a straight line—
# they follow a power law. To run a linear regression, we transform the data using logarithms.
# log(Radius)=β0​+β1​log(Mass)

# Create the model
model <- lm(log10(radius) ~ log10(mass), data = exo_clean)

# See the results
summary(model)

# Prepare data for clustering (using Mass and Radius)
cluster_data <- exo_clean %>% select(mass, radius) %>% scale()

# Run K-Means to find 3 groups (e.g., Rocky, Neptune-like, Gas Giant)
set.seed(123) 
clusters <- kmeans(cluster_data, centers = 3)

# Add the clusters back to your data for plotting
exo_clean$cluster <- as.factor(clusters$cluster)

# Plot the discovery!
ggplot(exo_clean, aes(x = mass, y = radius, color = cluster)) +
  geom_point(alpha = 0.6) +
  scale_x_log10() + scale_y_log10() +
  labs(title = "Machine Learning Discovery of Planet Types")

# Filter for Earth-sized and Super-Earths
rocky_planets <- exo_clean %>% filter(radius < 2)

# Run a linear model
rocky_model <- lm(log10(radius) ~ log10(mass), data = rocky_planets)

# The 'Estimate' for log10(mass) tells you the power-law relationship
summary(rocky_model)

install.packages("rpart")
library(rpart)

# Build a tree to predict Radius based on Mass
tree_model <- rpart(radius ~ mass, data = exo_clean)

# Visualize the tree
plot(tree_model)
text(tree_model)

install.packages("rpart.plot")
library(rpart.plot)
prp(tree_model, type = 4, extra = 1, faclen = 0, main = "Evolutionary Splits of Exoplanets")

candidates <- exo_clean %>%
  filter(radius > 0.5 & radius < 1.5) %>% # Earth-sized
  filter(temp > 200 & temp < 320)         # "Room temperature" range in Kelvin

# How many did you find?
nrow(candidates)

# View their names
print(candidates$name)

install.packages("randomForest")
library(randomForest)

# We need to create a 'label' for the machine to learn
exo_clean$is_habitable <- as.factor(ifelse(exo_clean$radius > 0.5 & 
                                             exo_clean$radius < 1.5 & 
                                             exo_clean$temp > 200 & 
                                             exo_clean$temp < 320, "Yes", "No"))

# Train the Forest (Predicting 'is_habitable' using mass and temp)
rf_model <- randomForest(is_habitable ~ mass + temp, 
                         data = exo_clean, 
                         na.action = na.omit, 
                         importance = TRUE)

# Which variable was more important for the prediction?
importance(rf_model)

# Add a flag to your main clean data
exo_clean$candidate_status <- ifelse(exo_clean$name %in% candidates$name, "Candidate", "Other")

# Plot them on the Mass-Radius chart
ggplot(exo_clean, aes(x = mass, y = radius, color = candidate_status)) +
  geom_point(alpha = 0.5) +
  scale_x_log10() + scale_y_log10() +
  scale_color_manual(values = c("Candidate" = "red", "Other" = "grey")) +
  theme_minimal() +
  labs(title = "Where do the Habitable Candidates sit?",
       subtitle = "Red dots represent your 28 discovered candidates")

install.packages("plotly")
library(plotly)

# Turn your last plot into an interactive one
p <- ggplot(exo_clean, aes(x = mass, y = radius, color = candidate_status, text = name)) +
  geom_point(alpha = 0.5) +
  scale_x_log10() + scale_y_log10()

ggplotly(p)

# Note: pl_insol is the column for Insolation Flux
goldilocks_candidates <- exo_data %>%
  select(name = pl_name, 
         radius = pl_rade, 
         mass = pl_bmasse, 
         flux = pl_insol, 
         temp = pl_eqt) %>%
  filter(
    radius > 0.5 & radius < 1.6,   # Earth-sized to Super-Earth
    flux > 0.25 & flux < 2.2       # Receiving "Goldilocks" levels of light
  )

nrow(goldilocks_candidates)

# Assuming 'candidates' is your temp-based list and 'goldilocks_candidates' is your flux-based list
elite_candidates <- intersect(candidates$name, goldilocks_candidates$name)

# How many are in both?
length(elite_candidates)

# Print the names of the most Earth-like planets in the known universe
print(elite_candidates)


# Flag the 36 Goldilocks planets
exo_clean_flux <- exo_data %>%
  mutate(status = ifelse(pl_name %in% goldilocks_candidates$name, "Goldilocks", "Other")) %>%
  filter(!is.na(pl_insol) & !is.na(pl_rade))

ggplot(exo_clean_flux, aes(x = pl_insol, y = pl_rade, color = status)) +
  geom_point(alpha = 0.4) +
  scale_x_log10() + 
  geom_vline(xintercept = c(0.25, 2.2), linetype = "dashed", color = "darkgreen") +
  annotate("text", x = 0.7, y = 50, label = "The Goldilocks Zone", color = "darkgreen") +
  labs(title = "The Solar Energy vs. Size Distribution",
       x = "Insolation Flux (Earth = 1.0)",
       y = "Planet Radius (Earth = 1.0)") +
  theme_minimal()