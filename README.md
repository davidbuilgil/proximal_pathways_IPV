# How does socioeconomic disadvantage increase intimate partner violence? Unstructured time as a proximal situational pathway

This repository contains the R code to reproduce the analyses reported in the accompanying paper, using data from the National Longitudinal Study of Adolescent to Adult Health (Add Health).

## Data access

The analyses were conducted using Add Health restricted-use data within the UNC Secure Research Workspace (SRW). The data are not included in this repository. Researchers can request access at:

https://addhealth.cpc.unc.edu/data/restricted-use-data/

The descriptive analyses use Waves I–VI, while the multivariate analyses use Waves III–VI.

## Reproducing the analyses

1. Download this repository and transfer the code into your SRW working folder using the approved file-transfer procedure.
2. Open the RStudio project within the SRW and update the file paths in the R scripts to match the location of the Add Health data and your working folder.
3. Ensure that the R packages required by the scripts are available in the SRW.
4. Run the scripts in `scripts/` in dependency order: data preparation and harmonization, descriptive analyses, within-between regression models, mediation analyses (500 bootstrap replications), and weighted sensitivity analyses.
5. Compare the results with those reported in the paper. The multivariate analytical sample comprises 13,437 respondents and 38,656 person-wave observations.

All restricted-use data must remain within the authorized secure environment. Analytical outputs must be approved for release before being exported from the SRW.

## Citation

If you use this code, please cite the accompanying paper and the relevant Add Health datasets.
