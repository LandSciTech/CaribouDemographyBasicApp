## How to Change or Update Data

First, you need to install the app. There are two ways to do so: 

1.  Downloading a version of the app that is bundled with all the software needed to run it and the caribou data, (See the [Releases page](https://github.com/LandSciTech/CaribouDemographyBasicApp/releases)) or 
2.  Installing the R package in your own version of R through the R console (See the [installation instructions](https://github.com/LandSciTech/CaribouDemographyBasicApp?tab=readme-ov-file#installation) for more details).

Only users who installed the R package through the R console, rather than using the bundled version, can modify the data included in the app.

The app uses caribou survival and recruitment data, and optionally disturbance data stored in a Google Sheet to calculate the demographic rates. This allows multiple users to collaborate on editing the data. This data is downloaded and used to fit the Bayesian models of survival and recruitment and the results are stored in the R package so that the models do not need to be re-fit every time the app is used.

**To change the data used in the app, follow these steps:**

1.  **Create a Google spreadsheet for your survey data.** The spreadsheet must follow the format used by this [example Google Sheet](https://docs.google.com/spreadsheets/d/1i53nQrJXgrq3B6jO0ATHhSIbibtLq5TmmFL-PxGQNm8/edit?usp=sharing). You can copy it and fill it in with your own data. The "recruit_data" and "surv_data" tabs must follow the format used by [bboutools](https://LandSciTech.github.io/bboutools/articles/bboutools.html#providing-data). The "population_estimates" tab provides an estimate of the female population size that will be used as a starting point for simulations. For each population provide a lower and upper bound of the estimated female population. If more than one year of population estimates is provided, only the most recent one will be used. The “disturbance” tab is optional and provides the disturbance information for each population. The “Anthro” column should be the percentage of the study area within 500 metres of human-induced (anthropogenic) disturbance, and the “Fire_excl_anthro” column should be the percentage of the remaining area that burned within the past 40 years. It is important to note that disturbance measurement methods must be consistent with Johnson et. al.’s [-@johnson_science_2020] national analysis. The "data_description" tab provides a space to describe the data that is reported in the other sheets in multiple languages. You can format the text in the description using the Markdown language, see [here](https://www.markdownguide.org/cheat-sheet/) for a cheat-sheet about this format.

2.  **Share your Google Sheet so that it can be accessed in the app.** Click the Share button on the top right of the Sheet. Then either give access to individual email accounts you want to be able to access the data or set the access to “Anyone with the link” can view the Sheet. Copy the link to share the Sheet.

3.  In the app, **click on the "Update Data" button, paste your link in the URL text box, and click "Update".**

4.  If necessary, you will be prompted to follow instructions to allow the app access to your Google Drive account. To avoid this you can change the settings on the Google Sheet to allow "Anyone with the link" to view your spreadsheet.

5.  **Wait while the model is re-fit, this could take \~ 5 mins.**

6.  The app will automatically update the demographic rates and projections based on the new data.

## Technical Details of Model Fitting {#technical-details}


The app uses the <a href="https://landscitech.github.io/caribouMetrics/"
target="_blank">`caribouMetrics`</a> R package to fit Bayesian models to caribou
demographic data. If disturbance data is not provided the
[`bboutools`](https://LandSciTech.github.io/bboutools/articles/bboutools.html)
methods are used; bboutools fits logistic Bayesian models of annual recruitment
and survival using generalized linear mixed-effects models where year is treated
as a random effect [@dalgarno2025]. If disturbance data is provided, a Beta
model is fitted with disturbance covariates and priors informed by national
demographic-disturbance relationships [@hughes_integration_2025]. See the <a
href="https://landscitech.github.io/caribouMetrics/dev/articles/compare-bayesian-models.html"
target = "_blank">caribouMetrics website</a> for a detailed comparison of the
two models.

The parameters needed to inform the demographic projections are extracted from
the Bayesian model. The parameters extracted include the mean, standard
deviation and 95% credible interval and also the interannual variation in these
parameters. It is necessary to extract the parameters from the model rather than
using the model directly so that the parameters can be modified to reflect
alternative scenarios. These models are only run when the data is updated and
the resulting rates are stored in the app and used to make projections.

The demographic rates for the population and the expected variation in them are
then used to populate the app for the "Current" scenario and to project the
expected female population over the next 20 years.
[`caribouMetrics::trajectoriesFromSummary()`](https://landscitech.github.io/caribouMetrics/reference/trajectoriesFromSummary.html)
is used to get sample trajectories from a model defined by the saved parameters.
Then
[`caribouMetrics::caribouPopGrowth()`](https://landscitech.github.io/caribouMetrics/reference/caribouPopGrowth.html)
is used to run a two-stage demographic model which projects the growth of the
population over 20 years. In addition, a mean population trajectory is produced
by using only the mean demographic rates in the demographic model, ignoring both
interannual variation and uncertainty about the means.

This demographic model is only re-run when "Run model" is clicked and one of the
inputs has changed. If an alternative scenario is added the same model is run
with the provided demographic rates to project the population under that
scenario.

# References
