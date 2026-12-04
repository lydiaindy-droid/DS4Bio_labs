## Bio41919/61919 Data Science for Biologists

## Group Assignment 5 (Data Visualization)
## 3 questions
## total score: 8 points



# Smith et al. (2003) compiled a database of the body mass of mammals
# of the late Quaternary period. Your goal is to calculate the average body mass
# of the species in each family.

# Q1 (1 points): Read the file `Smith2003_data.txt`,
# note that the file doesn’t have column names;
# column 7 contains the data on body mass (in log kilograms)
# The authors used -999 to mark missing data. Use NA instead.
# Add column names by carefully read Smith2003_about.txt.

# hint
mammals <- read.table("Smith2003_data.txt", header = T, sep="\t" , na.strings =-999)
colnames(mammals) <- c("Continent", "Status", "Order", "Family", "Genus", "Species", "Mass (log kilometers)", "Combined_Mass", "Reference")
mammals

# Q2: Average body mass
# a (1 points). Calculate the average body mass per order
# (using the combined mass column instead of the log mass)
# Note that some entries are duplicated, please filter to distinct entries by distinct() before calculating the mean or median values;
# Hint: remember na.rm=T when calculating mean or median values.

install.packages("dplyr")
library(dplyr)

order_mass <- mammals %>%
  distinct(Species, .keep_all = TRUE) %>%
  group_by(Order) %>%
  summarize(mean_mass = mean(Combined_Mass, na.rm = TRUE))
order_mass

# b (2 points). Plot the mean body mass per mammal order in a decreasing order
# When plotting the mean body mass values, take the log10 scale
# Produce a figure similar to "bodyMass_perOrder.pdf"

# Hint: for rotating the labels on x-axis, add the following line
# theme(axis.text.x = element_text(angle = 45,vjust=1,hjust=1))

install.packages("ggplot2")
library("ggplot2")

order_mass_sorted <- order_mass %>%
  arrange(desc(mean_mass)) %>%
  mutate(Order = factor(Order, levels = Order))

ggplot(order_mass_sorted, aes(x = Order, y = log10(mean_mass))) +
  geom_bar(stat = "identity", fill = "darkgrey") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(
    x = "Mammal Orders",
    y = "Body Mass (Log[g])"
  )


# Q3 (4 points). Extinction patterns of mammals in relation to their body mass.

# Each record of species is associated with a status
# extant: the species is currently present in the wild;
# extinct: extinct as of late Pleistocene
# historical: extinct within the last 300 years;
# introduction: an introduction to the continent;
# convert the column of Status to factor,
# with an ordered levels of extinct, historical, extant, introduction
# and calculate the median log10 body mass (use the Log Mass column) per status (1 points)
# don’t forget to filter duplicate entries.

status_mass <- mammals %>%
  distinct(Species, .keep_all = TRUE) %>%
  mutate(Status = factor(Status, levels = c("extinct", "historical", "extant", "introduction"))) %>%
  group_by(Status) %>%
  summarize(Median_log_mass = median("Mass (log kilometers)", na.rm = TRUE))

print(status_mass)


# May you think of graphic ideas of inspecting the pattern of species status
# in relation to their body mass? (2 points) From the pattern of body mass distribution per status,


mammals %>%
  #distinct(Species, .keep_all = TRUE) %>%
  mutate(Status = factor(Status, levels = c("extinct", "historical", "extant", "introduction"))) %>%
  ggplot(aes(x = Status, y = `Mass (log kilometers)`, fill = Status)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +
  labs(title = "Species Status in Relation to Body Mass",
       x = "Species Status", y = "Body Mass (Log[g])")


# what can you conclude regarding the extinction patterns of mammals
# in Pleistocene and Anthropocene? (1 points)

#The column, "Extinct", represents species extinct as of the late Pleistocene. Based on our boxplot, we can see that there is high median body mass of extinct species. This suggests that there was a size-selective pattern of extinction during this era. The past 300 years is represented by the column, "Historical". The fact that the Historical boxplot has a lower median value suggests that this era included a selectivity towards lower-mass mammals. This extinction pattern is less size-based than the Pleistocene.


# Please generate a figure and submit it to the Course forum->Graph Challenge
# Start a new thread with the title being your group name
# drag in the figure, provide a description of your figure
# include x,y axes, what you are displaying and the message you’d like to convey
# please choose ANONYMOUS POSTING