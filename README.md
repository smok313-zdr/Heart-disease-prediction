# Heart Disease Prediction Using Machine Learning

If you use this repository or build upon this project in your research, please cite the following publication:

`Zdrojewski, K. (2024). Analiza i porównanie wybranych algorytmów klasyfikacji w kontekście przewidywania chorób serca. Przegląd Teleinformatyczny, 12(30), 3-17. DOI: 10.5604/01.3001.0055.2028.`

### Background

The objective of this project is to investigate and compare selected supervised machine-learning classification algorithms for predicting the presence of heart disease.

Classification is a supervised learning task in which observations are assigned to predefined categories based on their features. In this project, the objective is binary classification: predicting whether a patient has heart disease based on selected clinical attributes.

The target variable, `heartDisease`, takes two categorical values:
- `TRUE` – presence of heart disease;
- `FALSE` – absence of heart disease.

The project examines the following algorithms:

- K-Nearest Neighbors (KNN);
- Support Vector Machines (SVM);
- Decision Trees;
- Random Forest.

Each algorithm is implemented in a separate R script.

## Dataset

The repository includes the `heart.csv` dataset, based on the Cleveland subset of the UCI Heart Disease dataset.

The dataset contains clinical attributes such as age, sex, chest pain type, resting blood pressure, cholesterol level, maximum heart rate, exercise-induced angina, and other diagnostic indicators.

Original dataset source:

[UCI Machine Learning Repository – Heart Disease](https://archive.ics.uci.edu/dataset/45/heart+disease)

### Results

The experiments produced the following classification results on the respective test sets:

| Algorithm      | Accuracy | Balanced Accuracy | Sensitivity | Specificity |
|----------------|----------|-------------------|-------------|-------------|
| KNN            | 0.8133   | 0.8461            | 0.9630      | 0.7292      |
| SVM            | 0.84     | 0.8377            | 0.8182      | 0.8571      |
| Decision trees | 0.7333   | 0.7329            | 0.7027      | 0.7632      |
| Random forest  | 0.8133   | 0.8129            | 0.7838      | 0.8421      |

<img src="https://github.com/user-attachments/assets/3f6397d4-0022-4de8-8831-afc3238c9f75" >

The reported accuracy values range from approximately 73.33% to 84.00%.

SVM achieved the highest accuracy, whereas KNN achieved the highest sensitivity and balanced accuracy among the evaluated models.

These results should be interpreted in the context of the experimental setup and its methodological limitations, described below.

## Methodological Limitations and Future Improvements

The current implementation involves several data-preprocessing and model-evaluation limitations that should be considered when interpreting the results.
First, observations containing missing values in selected attributes are removed before model training. This complete-case approach reduces the number of available observations and may affect the representativeness of the dataset.
Second, min-max normalization is currently performed before splitting the dataset into training and test sets. This means that information from the test set contributes to the calculation of scaling parameters. A more appropriate approach would be to fit the preprocessing transformations exclusively on the training data and then apply the same transformations to the validation and test sets.
Furthermore, the individual classification scripts use different random seeds and therefore different training and test partitions. This limits the comparability of the reported performance metrics.
The KNN implementation also evaluates different values of the parameter k using test-set accuracy. Hyperparameter selection should instead be performed using cross-validation or a separate validation set, leaving the test set exclusively for final model evaluation.
For a more robust comparison, future experiments should employ a common stratified data split, consistent preprocessing procedures, and cross-validation-based hyperparameter optimization. Imputation methods, such as mean or mode imputation, could also be investigated as an alternative to removing incomplete observations.
