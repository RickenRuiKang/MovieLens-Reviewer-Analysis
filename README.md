# MovieLens-Reviewer-Analysis
MMGMT 724 Final Research Project
# MovieLens Reviewer Analysis

MMGMT 724 Final Research Project

## 1. Project Objective

Our project investigates whether frequent reviewers tend to apply stricter rating standards and give lower movie ratings.

## 2. Shared Resources

- GitHub (R code and analysis):
  https://github.com/jheyu-wang/MovieLens-Reviewer-Analysis

- Google Drive (raw and cleaned datasets):
  https://drive.google.com/drive/folders/1JjkrxNHZsZA-Yyl4vTRrMs8ws0bzv_GF?usp=sharing

- Dataset: MovieLens Beliefs 2024 (Release 2)

We use GitHub to share code and research progress, and Google Drive to store large datasets.

## 3. How to Connect RStudio to GitHub

These steps only need to be completed once.

### Step 1: Accept the GitHub Invitation

Accept the collaborator invitation sent by the repository owner.

### Step 2: Check Whether Git Is Installed

Open RStudio, select the Terminal tab, and run:

```bash
git --version
```

If Git is not installed, download it from:
https://git-scm.com/downloads

### Step 3: Connect RStudio to Our Repository

In RStudio, go to:

File → New Project → Version Control → Git

Enter the following repository URL:

```
https://github.com/jheyu-wang/MovieLens-Reviewer-Analysis.git
```

Choose your preferred local directory and click Create Project.

All existing R scripts will be downloaded to your computer.

### Step 4: Download the Datasets

Download and unzip the original dataset from our shared Google Drive.

Run the following commands in the R Console:

```r
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/cleaned", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)
```

Copy all six CSV files and the original README.txt into the data/raw folder.

### Step 5: Project Structure

Your local project should look like this:

```
MovieLens-Reviewer-Analysis/
├── data/
│   ├── raw/
│   │   ├── movies.csv
│   │   ├── user_rating_history.csv
│   │   ├── ratings_for_additional_users.csv
│   │   ├── belief_data.csv
│   │   ├── movie_elicitation_set.csv
│   │   ├── user_recommendation_history.csv
│   │   └── README.txt
│   └── cleaned/
├── scripts/
│   └── 01_data_cleaning.R
├── outputs/
├── .gitignore
└── README.md
```

### Step 6: Install Required R Packages

If tidyverse is not already installed, run the following in the R Console:

```r
install.packages("tidyverse")
```

Check whether your datasets are available:

```r
getwd()
list.files("data/raw")
```

Open scripts/01_data_cleaning.R and click Source to reproduce the existing analysis.

## 4. How to Contribute Your Work

Follow these steps every time you work on the project.

### Step 1: Download the Latest Updates

Before starting, make sure your previous changes are saved and committed.

Run the following in the RStudio Terminal:

```bash
git pull origin main
```

This downloads the latest updates from other team members.

### Step 2: Write Your R Code

Create or edit your R script inside the scripts folder.

Please use relative file paths so everyone can run the same code on their computers.

For example:

```r
movies <- readr::read_csv("data/raw/movies.csv")
```

### Step 3: Save Your Work

- Mac: Command + S
- Windows: Ctrl + S

### Step 4: Check Your Changes

In the Terminal, run:

```bash
git status
```

### Step 5: Add Your Script

For example:

```bash
git add scripts/02_EDA.R
```

Replace the filename with your actual R script filename.

### Step 6: Commit Your Work

```bash
git commit -m "Completed exploratory data analysis"
```

Use a short message describing what you have completed.

### Step 7: Synchronize and Push to GitHub

```bash
git pull --rebase origin main
git push origin main
```

If Git asks you to authenticate, use GitHub's supported sign-in or credential manager.

If a merge conflict occurs, contact the team before proceeding. Do not force-push.

Refresh the GitHub webpage to confirm that your changes have been uploaded.

## 5. Suggested Script Organization

| Script | Purpose |
|---|---|
| 01_data_cleaning.R | Data import and cleaning |
| 02_EDA.R | Exploratory data analysis |
| 03_feature_engineering.R | Construct reviewer activity variables |
| 04_regression.R | Regression and fixed effects |
| 05_robustness.R | Robustness checks |

These are proposed scripts and responsibilities.

## 6. Current Research Progress

- [x] Create GitHub repository
- [x] Create shared Google Drive folder
- [x] Download and import six datasets
- [x] Examine dataset dimensions
- [x] Examine variable structures
- [x] Check overlapping reviewers
- [x] Examine belief response rates
- [x] Check historical time coverage
- [ ] Complete data quality assessment
- [ ] Clean and merge datasets
- [ ] Feature engineering
- [ ] Exploratory data analysis
- [ ] Regression analysis
- [ ] Robustness checks
- [ ] Final report and presentation

## 7. Preliminary Dataset Findings

| Dataset | Observations |
|---|---:|
| Movies | 105,071 |
| Original ratings | 2,046,124 |
| Additional ratings | 4,185,688 |
| Beliefs | 3,004,084 |
| Movie elicitation | 84,058 |
| Recommendations | 1,285,664 |

- Original reviewers: 4,418
- Additional reviewers: 12,490
- Overlapping reviewers: 0
- Combined reviewers: 16,908
- Combined rating observations before cleaning: 6,231,812
- Historical rating coverage: 1997–2024
- Belief nonresponse rate: approximately 98.8%

These findings are preliminary and subject to further data quality checks.

## 8. Git Commands Cheat Sheet

| Command | Purpose |
|---|---|
| git pull | Download latest updates |
| git status | Check local changes |
| git add | Select files to commit |
| git commit | Save a version of your work |
| git push | Upload changes to GitHub |

## 9. Team Collaboration Rules

1. Always pull the latest updates before starting work.
2. Never modify the original raw datasets.
3. Never upload large CSV files to GitHub.
4. Store cleaned datasets in Google Drive.
5. Use separate R scripts whenever possible.
6. Use relative file paths.
7. Write clear comments and descriptive commit messages.
8. Communicate with teammates before making major changes to shared scripts.
9. Preserve the original dataset license and citation information.

## 10. Data Source and Citation

MovieLens Beliefs 2024 Dataset (Release 2)

Official documentation:
https://files.grouplens.org/datasets/movielens/ml_belief_2024_data_release_2_README.txt

Aridor, G., Goncalves, D., Kong, R., Culver, D., and Konstan, J. A. (2024). The MovieLens Beliefs Dataset: Collecting Pre-Choice Data for Online Recommender Systems.
