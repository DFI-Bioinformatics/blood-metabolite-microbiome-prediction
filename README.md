# Blood Metabolite Profiling Detects Clinically Impactful Gut Dysbiosis: code and data for the manuscript

## Overview 
This repository contains analysis code for predicting gut microbiome composition and diversity from plasma metabolite profiles.

## Data Availability

Shotgun metagenomics (NCBI SRA) [PRJNA1420396](https://www.ncbi.nlm.nih.gov/bioproject/PRJNA1420396)<br>
Targeted metabolomics MICU [MSV000100781](https://massive.ucsd.edu/ProteoSAFe/dataset.jsp?accession=MSV000100781)<br>
Targeted metabolomics APS [MSV000103450](https://massive.ucsd.edu/ProteoSAFe/dataset.jsp?accession=MSV000103450)<br>
Targeted metabolomics AML [MSV000100516](https://massive.ucsd.edu/ProteoSAFe/dataset.jsp?accession=MSV000100516)<br>
Untargeted metabolomics [MSV000103450](https://massive.ucsd.edu/ProteoSAFe/dataset.jsp?accession=MSV000103450)<br>
Processed data files used in the analysis are stored in RData format here:<br>
[![DOI](https://zenodo.org/badge/1151566234.svg)](https://doi.org/10.5281/zenodo.25584761)


## Usage 
1. Make sure you have compatible versions of R and RStudio installed.
2. Download the files in this repo to a local drive in your computer.
3. Create a folder inside the repo location called 'data', download the collated_data_20261214.RData file from Zenodo link and copy it to the data folder.
4. Open `blood-metabolite-microbiome.Rproj` in RStudio. 
5. In RStudio interface, open the markdown file in analysis folder (manuscript_20261223.qmd).

## Requirements  
Analysis was performed using R 4.5.1, RStudio 2026.01.0+392 (2026.01.0+392), on Mac OS Tahoe 26.2.
Full session info and required packages list available in `sessionInfo.txt`.

## Citation 
If you use this code or data, please cite: 
``` [Citation pending publication] ``` 

## License 
MIT License 

## Contact
Ramanujam Ramaswamy (Ram)
ramanujam.r03@gmail.com
