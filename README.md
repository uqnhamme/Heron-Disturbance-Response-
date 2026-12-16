# Heron Disturbance Response
The following code is for the Heron Disturbance response paper and is uploaded per figure analysis in the manuscript. Update the working path in the code for your directory and use the data file provided here (i.e., reefcloud-point-summary-MEML_HeronReef_Coral-2026-01-14-filtered.csv.zip).  

The AI platform Claude Sonnet 5.5 (accessed 2026) was used for code development (e.g., debugging and correcting syntax), suggestions for analyses, and language editing of the manuscript. All AI-generated input was reviewed, tested, and revised by the authors, who confirmed the accuracy and reproducibility of the results and manuscript.

The finalized version of the manuscript used nine taxa / morphological groupings to delineate coral among geomorphic zones, the re-aggregation affects Figure 3 (scatterplot depicting bleached verse non-bleached coral during the 2024 thermal stress) and Figure 5 (nMDS ordinations). Refer to the "Heron-Figure3-plot-9labels.R" and "Heron-Figure5-plot-9labels.R" scripts for those revised analyses. 

Note - the seed was not set for the figure 5 analyses before publication (dispersion and permanova), this effects the exact p - values. The deposited code here has the seed set to 100. The values slightly differ, but no significance conclusions were changed. 
