# The plots and charts created here were based on code in the following sources:

#EMC Education Services (2015, Chp. 3.2) Data Science & Big Data Analytics: Discovering, Analyzing, Visualizing and Presenting Data, Wiley.
#Available at: https://doi.org/10.1002/9781119183686

# Gareth, J. (2021, passim.) An introduction to statistical learning: with applications in R, Springer
#Available at: https://www.vlebooks.com/Product/Index/2637364?page=0&startBookmarkId=-1 (Accessed 19 June 2026).

# Leon (2024) 'ggplot2 Facet Wrap in R: A Beginner's Guide', SQLPad, 29 April.
# Available at: https://sqlpad.io/tutorial/ggplot2-facet-wrap-r-beginners-guide/ (Accessed 19 June 2026).

# Liu, P. (2023, chp. 4) The statistics and machine learning with R workshop: unlock the power of efficient data science modeling with this hands-on guide, Packt Publishing.
# Available at: https://portal.igpublish.com/book/PACKT0007243?dtbs=packt (Accessed 19 June 2026).

# Radečić, D. (2021) 'How to Make Stunning Boxplots in R: A Complete Guide to ggplot Boxplot',
# Appsilon, 09 December. Available at: https://www.appsilon.com/post/ggplot2-boxplots (Accessed 20 June 2026).

# R for Data Science (n.d.) 16  Factors. Available at: https://r4ds.hadley.nz/factors.html
# (Accessed 18 June 2026).

# Rstats 101 (2026) How to Create a Correlation Matrix in R.
# Available at: https://rstats101.com/statistics/how-to-correlation-matrix-in-r (Accessed 19 June 2026).

# r-statistics.co (n.d.) ggplot2 Tutorial: How to Make Any Plot in R (40+ Examples)
# Available at: https://r-statistics.co/ggplot2-Tutorial-With-R.html (Accessed 18 June 2026).

# r-statistics.co (n.d.) Top 50 ggplot2 Visualizations - The Master List (With Full R Code).
# Available at: https://r-statistics.co/Top50-Ggplot2-Visualizations-MasterList-R-Code.html (Accessed 18 June 2026).

# Sanderson, S.P. (2023) 'Kernel Density Plots in R', R-Bloggers, 31 August.
# Available at: https://www.r-bloggers.com/2023/08/kernel-density-plots-in-r/ (Accessed 20 June 2026)

# Sanderson, S.P. (2023) 'Simplifying Data Transformation with pivot_longer() in
# R’s tidyr Library', R-bloggers, 05 June.
# available at: https://www.r-bloggers.com/2023/06/simplifying-data-transformation-with-pivot_longer-in-rs-tidyr-library/
# (Accessed 20 June 2026).

# Statistics Globe (n.d.) Draw Histogram and/or Density for Each Column of Data Frame in R (3 Examples)
# Available at: https://statisticsglobe.com/histogram-density-for-each-column-data-frame-r (accessed 20 June 2026).

# The Epidemiologist R Handbook (2024) 12 Pivoting Data.
# Available at: https://www.epirhandbook.com/en/new_pages/pivoting.html (Accessed 20 June 2026).

# Tutorial Gateway (n.d.) R ggplot2 Density Plot.
# Available at: https://www.tutorialgateway.org/r-ggplot2-density-plot/ (Accessed 20 june 2026).

# Warnes, M.G.R., Bolker, B., Bonebakker, L., Gentleman, R., Huber, W. and Liaw, A., (2016) Package ‘gplots’. Various R programming tools for plotting data,
# available at: https://scholar.googleusercontent.com/scholar?q=cache:-vmV5V0dAigJ:scholar.google.com/+density+plot+in+r&hl=en&as_sdt=0,5 (Accessed 19 June 2026)

install.packages("psych")
install.packages("corrplot")
install.packages(c("tidyverse"))

library(psych)

# this takes a csv file created using Python in the Jupyter Notebook
# used during the data pre-processing stage of the study.
# it creates a summary statistics table to be used during data visualisation.

df <- read.csv("processed_grid_data.csv")
describe(df)
stats_table <- round(describe(df), 2)
write.csv(stats_table,
          "summary_statistics.csv",
          row.names = TRUE)

library(ggplot2)

# The code below takes a csv file created during the data pre-processing stage and
# creates a bar chart showing the percentage of observations or each class. It
# begins by converting the target column into a factor i.e. a categorical variable.
# x = target means that the class labels are on the x-axis
# the geom_bar() function counts how many observations belong to each class.
# To display proportions, it then divides each count by the total number of observations.
# The fill argument is used to colour the bars steelblue
# scale_y_continuous() function here formats the y-axis as percentages
# labs() adds labels to the chart.
# theme() controls the appearance of the chart rather than the data

df2 <- read.csv("class_distribution.csv")
df2$target <- as.factor(df2$target)
ggplot(df2, aes(x = target)) +
  geom_bar(aes(y = ..count.. / sum(..count..)), fill = "steelblue") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Class Distribution of Grid Stability",
    x = "Class",
    y = "Percentage"
  ) +
  theme_minimal()

library(corrplot)

# This creates a correlation matrix, starting with using the cor() function to
# calculate Pearson correlation coefficients between all variables.
# The corrplot() function then uses the cor_matrix object to create the actual
# correltaion matrix. The method argument can take 7 different values, here the
# color value means that the square in the matrix will be coloured.
# The colorRampPalette value for the col argument sets a colour gradient to show
# correlation. 
# The upper value for the type argument measn that only the top half of the heatmap
# is displayed - omitting this results in a larger more unwieldly heatmap that
# replicates the upper half values.
# The last two arguments display text in black.
cor_matrix <- cor(df)
round(cor_matrix, 3)
corrplot(
  cor_matrix,
  method = "color",
  col = colorRampPalette(c("blue", "white", "red"))(200),
  type = "upper",
  order = "hclust",
  addCoef.col = "black",
  tl.col = "black"
)

library(tidyverse)
library(tidyr)

# Creating a density plot first involves using the pivot_longer() function to convert
# the data from wide to long format.
# It takes columns that represent different variables and turns the into key-value pairs.
# This is because ggplot2 expects all values to plotted in a single column.
# The cols argument selects all the columns in df. The names_to argument then
# creates a new column called Variable. This contains the original column names.
# The values_to argument creates a new column called Value. This contains the values
# from the original column. The pivot_longer() function allows the facet_wrap()
# function to create a separate density plot for each variable using the Variable column.
# The geom_density() function is used to draw the density curve, filled with steelblue 
# and with alpha argument is used to create the fill semi-transparent. 
df_long <- pivot_longer(
  df,
  cols = everything(),
  names_to = "Variable",
  values_to = "Value"
)

ggplot(df_long, aes(x = Value)) +
  geom_density(fill = "steelblue", alpha = 0.6) +
  facet_wrap(~ Variable, scales = "free", ncol = 4) +
  labs(
    title = "Density Distributions of Predictor Variables",
    x = "Value",
    y = "Density"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

df3 <- read.csv("grid_data_with_stabf.csv")

# The code below takes a csv file created during the data pre-processing stage and
# creates boxplots by stability class. It uses the factor() function to convert
# the target variable from the values 0 an 1 into "Unstable" and "Stable" labels.
# The pivot_longer() function is used for the same reasons described above, except
# here the cols argument is used to keep the target column unchanged.
# The facet_warp() function then creates a separate boxplot for each column.
df3$target <- factor(
  df3$target,
  levels = c(0, 1),
  labels = c("Unstable", "Stable")
)
df_long <- df3 %>%
  pivot_longer(
    cols = -target,
    names_to = "Variable",
    values_to = "Value"
  )
ggplot(df_long, aes(x = target, y = Value, fill = target)) +
  geom_boxplot() +
  facet_wrap(~ Variable, scales = "free", ncol = 4) +
  labs(
    title = "Distribution of Predictor Variables by Grid Stability Class",
    x = "Grid Stability Class",
    y = "Value"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

# The is a series of scatterplots using the same df3 object from above, which was
# created from a csv file created in the data pre-processing stage of the study.
# The aes of the ggplot has with tau1 on the x-axis, tau2 on the y-axis,
# with the colour argument using the target variable, i.e. the stability class.

ggplot(df3, aes(x = tau1, y = tau2, colour = target)) +
  geom_point(alpha = 0.4, size = 1.2) +
  labs(
    title = "Relationship Between tau1 and tau2 by Stability Class",
    x = "tau1",
    y = "tau2",
    colour = "Class"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggplot(df3, aes(x = tau1, y = g1, colour = target)) +
  geom_point(alpha = 0.4, size = 1.2) +
  labs(
    title = "Relationship Between tau1 and g1 by Stability Class",
    x = "tau1",
    y = "g1",
    colour = "Class"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggplot(df3, aes(x = g1, y = g2, colour = target)) +
  geom_point(alpha = 0.4, size = 1.2) +
  labs(
    title = "Relationship Between g1 and g2 by Stability Class",
    x = "g1",
    y = "g2",
    colour = "Class"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

