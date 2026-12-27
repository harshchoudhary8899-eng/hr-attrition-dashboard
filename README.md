# HR attrition dashboard

An R Shiny dashboard asking: who is leaving, and how far can we trust a prediction?

## Run it
1. Download `HRDataset_v14.csv` from [Kaggle](https://www.kaggle.com/datasets/rhuebner/human-resources-data-set) into `data/`.
2. In R: `install.packages(c("shiny","shinydashboard","ggplot2","randomForest","pROC"))`
3. From this folder: `shiny::runApp()`

## Results (repeated 5-fold cross-validation, 311 employees)
| Model | Accuracy | Recall | AUC |
|---|---|---|---|
| Baseline (majority class) | 0.666 | 0.000 | 0.500 |
| Logistic regression | 0.661 | 0.002 | 0.540 |
| Random forest | 0.581 | 0.212 | 0.472 |

Neither model beats the baseline in a useful way: salary, engagement, satisfaction and absences carry little signal here.

## Limitations
Small, fictional teaching dataset. Group differences are not causes. Not for decisions about individuals.

## Survival analysis
Kaplan-Meier retention curve and a Cox model, using years since hire. Absences may build up with time in the job, so read its effect with care.

## Views
The selector shows all leavers, resignations only, or dismissals only. The results table above is for all leavers.

## Screenshots
<img width="1917" height="1020" alt="image" src="https://github.com/user-attachments/assets/d12f99d4-18f8-4e4e-8a52-1ee486e0e362" />

<img width="1917" height="1017" alt="image" src="https://github.com/user-attachments/assets/e0e50326-cbc9-4877-9e07-baa992e3d277" />
<img width="1917" height="1020" alt="image" src="https://github.com/user-attachments/assets/2a2cf6d9-49c8-4a30-8bda-a044cfe78a66" />


