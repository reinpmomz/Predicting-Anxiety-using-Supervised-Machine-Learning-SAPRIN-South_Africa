# Predicting-Anxiety-using-Supervised-Machine-Learning-SAPRIN-South_Africa
Predicting Anxiety in SAPRIN HDSS Nodes, South Africa using Supervised Machine Learning

## Background

Anxiety disorders are an important public health concern, contributing substantially to the global burden of mental health conditions. In South Africa, the burden of anxiety may be influenced by a complex interplay of sociodemographic, socioeconomic, household, and individual-level factors. Identifying individuals at increased risk of anxiety using routinely collected population-based data could support early identification and inform targeted mental health interventions. Supervised machine-learning approaches offer opportunities to identify complex patterns and interactions among risk factors that may not be adequately captured by conventional statistical approaches. This study aimed to develop and evaluate supervised machine-learning models for predicting anxiety among individuals participating in the South African Population Research Infrastructure Network (SAPRIN).

## Setup

We are assuming you have `R Software` and `RStudio IDE` installed. If not, you can download and install [**R software**](https://www.r-project.org/), followed by [**RStudio/Posit IDE**](https://posit.co/download/rstudio-desktop/).

## Data

The data used for analysis is available from the [**SAPRIN Data Repository**](https://saprindata.samrc.ac.za/) under the **SAPRIN Mental Health Data Prize 2022** collection via identifiers https://doi.org/10.23667/SAPRIN.SMHDPIEE2022, https://doi.org/10.23667/SAPRIN.SMHDPISO2022, https://doi.org/10.23667/SAPRIN.SMHDPHHS2022, https://doi.org/10.23667/SAPRIN.SMHDPHHAS2022, https://doi.org/10.23667/SAPRIN.SMHDPICS2022, https://doi.org/10.23667/SAPRIN.SMHDPHHCS2022. One needs to register and request permission to utilize the publicly available datasets in the Repository. 

After permission is granted, download the Demographic surveillance datasets in the form of Stata DTA files and save them in a local folder. Each surveillance dataset has its individual folder that contains 1 Stata DTA file for Individual exposure episodes (SAPRIN.MHDPIEE2022.dta), Individual status observations (SAPRIN.MHDPISO2022.dta), household status observations (SAPRIN.MHDPHHS2022.dta), household asset status observations (SAPRIN.MHDPHHAS2022.dta), individual COVID-19 (SAPRIN.MHDPICS2022.dta), household COVID-19 (SAPRIN.MHDPHHCS2022.dta)

- **Data used for analysis:** Folders `SAPRIN.MHDPHHAS2022`, `SAPRIN.MHDPHHCS2022`, `SAPRIN.MHDPHHS2022`, `SAPRIN.MHDPICS2022`, `SAPRIN.MHDPIEE2022`and `SAPRIN.MHDPISO2022`

## Tools/Materials

1. Shape files for South Africa obtained from [**OCHA - HUMANITARIAN DATA EXCHANGE(HDX)**](https://data.humdata.org/dataset/cod-ab-zaf) are in the _data_ sub-folder of this repository.

2. The `saprin_recode_file.xlsx` file in the [2.load_data_and_clean folder](./2.load_data_and_clean) contains: 
    
    1. phq2 and gad2 cutoff threshold value in the _tools_cutoff_ sheet.

    2. Data dictionary about the data of the Demographic surveillance datasets in the _HHAS_rename_vars_, _HHCS_rename_vars_, _HHS_rename_vars_, _ICS_rename_vars_, _IEE_rename_vars_ and _ISO_rename_vars_ sheets.

    3. Data dictionary about the final merged variables in the _merged_rename_vars_ sheet.
  
    4. Guide to the cleaned dataset that includes new variables created, variables used for descriptive and inferential analysis, variables for visualization, and variables used in calculating reliability in the _selected_vars_ sheet. 
   
    5. Variables used in descriptive analysis that are not required for further analysis, i.e., Machine learning (ML) in the _drop_selected_vars_ sheet.
    
    6. _model_params_ sheet that contains various seed values, test_train_ratio value, corr_threshold value and ML train fold value.
  
    7. _positive_class_ sheet that contains the category label of the positive class in the dataset to be used in the ML pipeline.
  
    8. _model_names_ sheet that contains a list of abbreviated ML algorithms and their full names used in the analysis.

    9. _data_names_train_ sheet that contains a list of sampling methods used for the training data in the analysis.

    10. _performance_evaluation_ sheet that contains a list of performance metrics used for ML evaluation.

## Run

After cloning the repository or downloading the ZIP, you also need the data files (**Data used for analysis**) in the _data_ sub-folder of _Predicting-Anxiety-using-Supervised-Machine-Learning-SAPRIN-South_Africa_ folder.

Open `RStudio` then set your working directory to the _Predicting-Anxiety-using-Supervised-Machine-Learning-SAPRIN-South_Africa_ folder. 

- If you get data for this project, it is advisable to work on a high-computational-power `RStudio Server` setup or a laptop/desktop with preferably 64GB of RAM and run individual files. 

- To run individual files, open the `main.R` script and run from the beginning.

## Model Deployment

We are utilising the R vetiver framework for Machine learning operations (MLOps). MLOps is a set of practices to deploy and maintain machine learning models in production reliably and efficiently. 

The goal of vetiver is to provide fluent tooling to version, share, deploy, and monitor a trained model. Functions handle both recording and checking the model’s input data prototype, and predicting from a remote API endpoint. The vetiver package is extensible, with generics that can support many kinds of models, i.e., `caret`, `tidymodels`.

The file `vetiver_best_model.R` in the [9.deployment folder](./9.deployment) shows the vetiver workflow as follows:

1. Read the best caret-trained model `best_model_caret.rds` in the [Output folder](./Output)
2. Create a feature test data set from `sample_features.rds` in the [Output folder](./Output)
3. Create a vetiver model object
4. Test the REST API (optional)
5. Version the model locally using boards for deployment
6. Generate API + Docker assets, i.e., `Dockerfile`, `plumber.R`, `vetiver_renv.lock`.

## GitHub Actions

GitHub Actions is a continuous integration and continuous delivery (CI/CD) platform that allows you to automate your software development workflows directly within your GitHub repository.

This repository uses GitHub Actions to automate the build and deployment of a Vetiver API as a Docker image. See `deploy.yml` in the [github workflows folder](.github/workflows)

The YAML file uses GitHub repository secrets for referencing the `DOCKER_USERNAME` and `DOCKER_PASSWORD`. To configure Docker Hub authentication for your GitHub Actions workflow, follow these steps.
1. Generate a Docker Hub Personal Access Token
   1. Log in to Docker Hub.
   2. Click your profile icon.
   3. Navigate to Account settings.
   4. Select Personal access tokens.
   5. Click Generate new token.
   6. Provide a description, e.g., "Predicting-Anxiety_github actions".
   7. Set the appropriate access permissions: **Read & Write** – required if GitHub Actions will push Docker images to Docker Hub.
   8. Generate and copy the token. **Important: Copy the token immediately because Docker Hub may not display it again.**
    
2. Add GitHub repository secrets
   1. Open your GitHub repository.
   2. Navigate to **Settings → Secrets and variables → Actions**.
   3. Select **New repository secret**.
   4. Add the following two secrets: `DOCKER_USERNAME (Your Docker Hub username)` and `DOCKER_PASSWORD (Your Docker Hub Personal Access Token)`

## Docker image

Pull the API image from Docker Hub
```bash
docker pull reinpmomz/anxiety-saprin-southafrica-api:latest
```

Run the API image in detached mode
```bash
docker run --name anxiety-saprin-southafrica-api -p 8001:8000 -d --restart unless-stopped reinpmomz/anxiety-saprin-southafrica-api:latest
```

Check that the container is running
```bash
docker ps -a
```

**Health Check - Check whether the API is running**
```bash
http://localhost:8001/ping
```
**Model metadata - View model information**
```bash
http://localhost:8001/metadata
```
**Input data prototype - Expected prediction inputs**
```bash
http://localhost:8001/prototype
```
**Swagger UI API documentation - Interactive interface for exploring the API**
```bash
http://localhost:8001/__docs__/
```
**OpenAPI specification for your Vetiver API in JSON format**
```bash
http://localhost:8001/openapi.json
```

Check logs
```bash
docker logs -f anxiety-saprin-southafrica-api
```
