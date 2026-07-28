# The plots and charts created here were based on code in the following sources:

# acavadomuncher22 (2021) 'Making bar plots using ggplot in R', R-bloggers, 29 March.
# Available at: https://www.r-bloggers.com/2021/03/making-bar-plots-using-ggplot-in-r/ (Accessed 16 July 2026).

# CAMIS (n.d.) McNemar’s test in R. Available at: https://psiaims.github.io/CAMIS/R/mcnemar.html (Accessed 18 July 2026).

# Cao, L. and Okeke, D. (n.d.) 'Introduction to McNemar’s Test', RPubs by RStudio.
# Available at: https://rpubs.com/deidreokeke/mcnemar_test (Accessed 18 July 2026)

# EMC Education Services (2015, Chp. 3.2) Data Science & Big Data Analytics: Discovering, Analyzing, Visualizing and Presenting Data, Wiley.
# Available at: https://doi.org/10.1002/9781119183686

# Herrero, E.P. (2022) 'Confusion Matrix in R', Energycode, 09 March.
# Available at: https://www.energycode.org/posts/09032022-confusion-matrix/ (Accessed 21 June)

# GeeksForGeeks (2025) How to Perform McNemar’s Test in R.
# Available at: https://www.geeksforgeeks.org/r-machine-learning/how-to-perform-mcnemars-test-in-r/ (Accessed 18 July 2026).

# Iannone, R., Cheng, J., Schloerke, B., Haughton, S., Hughes, E., Lauer, A., François, R.,
# Seo, J., Brevoort, K., Roy, O., Posit Software and PBC (n.d) gt.
# Available at: https://gt.rstudio.com/ (Accessed 17 July 2026).

# MangoHost (n.d.) Confusion Matrix in R – Evaluate Classification Models.
# Available at: https://mangohost.net/blog/confusion-matrix-in-r-evaluate-classification-models/ (Accessed 18 July 2026).

# Oliver, J. (2026) Heatmaps in R.
# Available at: https://jcoliver.github.io/learn-r/006-heatmaps.html (Accessed 17 July 2016),

# The Epidemiologist R Handbook (2024) 12 Pivoting Data.
# Available at: https://www.epirhandbook.com/en/new_pages/pivoting.html (Accessed 20 June 2026).

# Zubair (2025) 'Count Function in R I dplyr::count()', RStudioDataLab, 09 July.
# Available at: https://www.rstudiodatalab.com/2024/05/count-function-in-r-i-dplyrcount.html 
# (Accessed 18 July 2026).

install.packages(c("tidyverse"))

library(readr)

# this uses the csv files created using Python in the Jupyter Notebook
# used during the model implementation stage of the study.
# It creates two objects that are bound together in the results object,
# used throughout the code to create plots etc

baseline <- read.csv("model_evaluation_results.csv")
optimised <- read.csv("optimised_model_evaluation_results.csv")

# this is to create a Version column so that the baseline and
# the optimised columns can be compared.

baseline$Version <- "Baseline"
optimised$Version <- "Optimised"

results <- rbind(baseline, optimised)

# this package creates tables
library(gt)

# this creates a table of all the metric results rounded to 3 decimal places
# from the baseline models and then the optimised models
# when provided with table data, 
# simply using the gt() function on its own will create a table.
# although does not have any here, it can be styled in various ways
# fmt_number() function is used for formatting numeric values in a gt table
model_performance_table <- results %>%
  gt()  %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 3
  )

gtsave(model_performance_table, "model_performance_table.png")

# This creates a summary table ranking results by model and its MCC score
# arranged in descending order with the best model at the top.
library(dplyr)

mcc_ranking <- results %>%
  arrange(desc(MCC)) %>%
  select(Model, MCC)

library(gt)

mcc_table <- mcc_ranking %>%
  gt() %>%
  fmt_number(
    columns = MCC,
    decimals = 3
  )

write.csv(mcc_ranking, "mcc_ranking.csv", row.names = FALSE)

gtsave(mcc_table, "mcc_ranking.png")


library(ggplot2)

# this removes the name 'Optimised' from the Model column in the results object
# the baseline models and optimised models will be differentiated by colour
# as is defined in the ggplot below, comparing models. 

results$Model <- gsub("^Optimised ", "", results$Model)

# the ggplot creates a bar chart comparing models on the Accuracy metric 
# A Version column created at the start of the code to be used when needed for
# comparing optimised and baseline models. it is used here by the fill parameter
# to colour the bars according to model version. 
# in the geom_bar() function, in the stat argument the identity value is used
# so that the Accuracy values are used as bar height.The position values is used
# to ensure that bars for different versions are placed side-by-side
# instead of stacked.
# in element_text, the angle argument tilts the x-axis labels by 45 degrees
# this makes them easier to read. The hjust argument positions text.
ggplot(results,
       aes(x = Model,
           y = Accuracy,
           fill = Version)) +
  geom_bar(stat="identity",
           position="dodge") + 
  labs(title="Model Accuracy") +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1))
  
library(tidyverse)
library(tidyr)

# when creating a heatmap with ggplot2 the data should be in long format
# the results object is currently in a wide format, i.e. there is
# one row per model with separate columns for the evaluation metrics
# in the long format, each row contains a single metric and its value
# Logistic Regression Accuracy 0.818
# Logistic Regression Precision 0.776
# And so on

# the pivot_longer() function reshapes data by turning columns into rows.
# it does this by first using the cols argument to takes the specified columns
# and turn them into rows. Model and Version are kept so that they can
# be repeated for each row.
# the names_to argument is used to create and name the new column that 
# contains the old columns. The Metric value, then, is a column containing all
# the different evaluation metrics.
# The values_to argument is used to create and name a new column
# containing the old column values. The Value value is the actual data values from the 
# old columns. The Value column contains all the values of the dataset.
heatmap_data <- results %>%
  pivot_longer(
    cols = c(Accuracy, Precision, Recall, F1, ROC_AUC, MCC),
    names_to = "Metric",
    values_to = "Value"
  )

# using the heatmap_data dataset, this creates a heatmap comparing the
# performance of both model versions across all metrics
# the x-axis parameter is the Metric column created above, while the
# y-axis parameter is the Model column was created for the ggplot above comparing
# model performance across all metrics
# the fill parameter is the numerical result that controls tile colour.
# _tile creates heatmap tiles with a white border.
# _text writes the numerical value to 3 decimal places within each tile.
# scale_fill_gradient creates colours according to value, with darker blue
# for higher values. 
# The Version column created earlier is used again, here to by facet_wrap to
# create separate heatmaps for each Version.

library(ggplot2)

ggplot(heatmap_data,
       aes(x = Metric,
           y = Model,
           fill = Value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.3f", Value)), size = 3) +
  scale_fill_gradient(low = "white", high = "steelblue") +
  facet_wrap(~Version) +
  labs(title="Model Perfomance Across All Metrics") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))


# This creates a horizontal bar chart using coord_flip to flip the x and y-axes,
# showing each model and its MCC score. The reorder value is used to order the Model
# categories based on their MCC values instead of alphabetically. 
# The sprintf value formats the MCC values as text, to 3 decimal places.
# The ylim() function sets the limits of the y-axis. here it is the highest ranking
# MCC score + 0.05. This leaves space for the MCC value to be disapleyd at the
# end of the bar.
ggplot(mcc_ranking,
       aes(x = reorder(Model, MCC),
           y = MCC)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  geom_text(aes(label = sprintf("%.3f", MCC)),
            hjust = -0.1,
            size = 3.5) +
  labs(
    title = "Model MCC Performance",
    x = "Model",
    y = "MCC"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  ) +
  ylim(0, max(mcc_ranking$MCC) + 0.05)

library(readr)
library(dplyr)
library(ggplot2)

# This reads the predictions from the csv file created with Python in the 
# Jupyter Notebook, which is a concatenation of the predictions made by all the
# optimised models 
predictions <- read_csv("optimised_model_predictions.csv")

# When provided with a dataset and a model, this function plots a confusion matrix
# heatmap. The dplyr count() function calculates the frequencies of each Actual and
# Predicted combination. A confusion matrix needs discrete classes, factor()
# creates the numeric values 1 and 0 into categorical variables.
# The colour scale of the heatmap is controlled by scale_fill_gradient.
# Instead of having 0 and 1 as labels on the x and y-axes, scale_discrete()
# changes these to Unstable and Stable to make the heatmap easier for the reader
# to understand.

plot_confusion_matrix <- function(data, model_name) {
  
  cm <- data %>%
    count(Actual, Predicted)
  
  ggplot(cm,
         aes(x = factor(Predicted),
             y = factor(Actual),
             fill = n)) +
    geom_tile(color = "white") +
    geom_text(aes(label = n), size = 6) +
    scale_fill_gradient(low = "white", high = "steelblue") +
    scale_x_discrete(labels = c("0" = "Unstable", "1" = "Stable")) +
    scale_y_discrete(labels = c("0" = "Unstable", "1" = "Stable")) +
    labs(
      title = paste("Confusion Matrix:", model_name),
      x = "Predicted Class",
      y = "Actual Class",
      fill = "Count"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}
# This isolates the predictions relating to the optimised MLP model by filtering the
# predictions object to extract only the columns relating to the optimised MLP model.
# It then uses the plot_confusion_matrix function to plot a confusion matix heatmap
# for the optimised MLP model predictions.

mlp_predictions <- predictions %>%
  filter(Model == "Optimised Multi-Layer Perceptron")

plot_confusion_matrix(
  mlp_predictions,
  "Optimised Multi-Layer Perceptron"
)

# This does the same as the previous code for the SVM model

svm_predictions <- predictions %>%
  filter(Model == "Optimised Support Vector Machine")

plot_confusion_matrix(
  svm_predictions,
  "Optimised Support Vector Machine"
)

# This performs McNemar's test. It begins by creating a data frame, a new table
# containing the true class, i.e., actual labels from the training data,
# and the predictions made by both the MLP and SVM models for each test instance.
# Next, the comparison object creates new columns (MLP_Correct and SVM_Correct)
# comparing the whether the prediction made by each model was correct (TRUE)
# or incorrect (FALSE) for every test instance.
# The code then uses these columns to create a 2x2 contingency table.
# This shows when both models were correct, both were incorrect,
# only the MLP was correct and only the SVM was correct.
# The mcnemar.test() function then performs McNemar's test on this table.
comparison <- data.frame(
  Actual = mlp_predictions$Actual,
  MLP = mlp_predictions$Predicted,
  SVM = svm_predictions$Predicted
)

comparison$MLP_Correct <- comparison$MLP == comparison$Actual
comparison$SVM_Correct <- comparison$SVM == comparison$Actual

mcnemar_table <- table(
  comparison$MLP_Correct,
  comparison$SVM_Correct
)

mcnemar_table
mcnemar.test(mcnemar_table)
