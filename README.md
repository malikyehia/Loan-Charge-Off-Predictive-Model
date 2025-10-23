# Loan-Charge-Off-Predictive-Model
At the beginning of the semester, my team and I were given a raw dataset and an objective to explore the data, transform the data, and build a predictive model that may be useful.

We began exploring the data, as it was quite large and broad. We built visuals to help us gain a better understanding of the data and areas of the data where value could be derived. We then reshaped our data to have a purpose, transformed columns for consistency and to ensure that they were model ready, and conducted outlier analysis using SQL. 

We then took our transformed, focused dataset to R Studio, where we built a regression model. We conducted coefficient analysis to determine which variables would be strong predictors, while avoiding too many variables in fear of overfitting, ran a train/test split on our data, and created a binary flag for loan status. We were satisfied with our result which was a model that could predict whether a car loan in the midwest region is likely to charge off or not. 

The next phase of this project was centered around model testing, where we calculated the AUC score, ROC curve, and built a confusion matrix of our model.
