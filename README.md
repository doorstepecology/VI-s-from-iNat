Doorstep Ecology VI Score Calculator

An R-based tool designed to calculate Vegetation Integrity (VI) scores from digitally vouchered (iNaturalist) plant records, aligned with the NSW Biodiversity Assessment Method (BAM).

***The instructions below assume familiarity with the NSW BAM and iNaturalist. This tool runs in R, but is designed to be friendly for non-programmers. No liability is accepted and no promises about the accuracy of the outputs made. For updates or support contact doorstepecology@gmail.com 



📄 How it works (in brief):

1. Visit an area with native plants in it, make observations using iNaturalist.
2. Fill out observation fields (VI sub-components) on iNat.
3. Run the calculate_vi() function in .



You then get a html that resembles a neatly filled out survey sheet, hyperlinked to the voucher records on iNaturalist. It's like a neatly organised index of a digital photo album, with VI calculation. The layout is set up with time-efficient ongoing monitoring in mind - print it out to complete your next visit of the plot in a fraction of the time!



📄 Data entry on iNat

Fill out a matching survey ID for all observations in the plot, for example the survey ID "AA full floristics". These are set in the obs field: "Doorstep Ecology Virtual Herbaria" (or you can set your own obs field up in iNat)

Fill out the field "Doorstep Ecology VI data; foliage cover" for all native plant observations with that survey ID

Fill out the obs field "Doorstep Ecology VI data; Tree stem size class (dbh)" for observations of species which are trees, 

Pick an obs of a single plant in the plot (I usually use the largest tree), we refer to that as the "anchor observation". You only need to fill out the fields which apply to the whole plot once, in association with this anchor. These fields are:
Doorstep Ecology VI data; chosen PCT
Doorstep Ecology VI data; Log length (m)
Doorstep Ecology VI data; Litter cover

And voila! Above is all the data entry needed to be added to iNat obs to get a VI score from them.

You may want to re-use the same observations and adjust the obs field entries for future surveys (save the picture-taking effort), in this case it is easy to use the last output html as a pre-filled survey-sheet. Nonetheless, you can always make new observations of previously recorded species, as well as of previously undetected species, at later dates. Bear in mind that the R script prioritises obs field data from the most recent observation, for each species these are filled out for.

It may  be helpful to know that most of the above data entry steps are *much* faster when using the iNaturalist batch edit tool.



📄 Notes when using the R script

The taxonomy used in the NSW Government growth-forms table does not always align with the taxonomy on iNat, if this happens you will be prompted to assign a growth-form group manually for the affected taxa (this is saved in your R workspace between sessions).

If you know how to edit the R script (or can ask an LLM to help you), feel free to set up your own obs fields on iNat (eg substituting "Doorstep Ecology" with something specific to you.)

Data Inputs:
observations-*.csv: Exported iNaturalist observations (please note, the observations need to be annotated with observation fields in line with a specific methodology)
bionet-native-species-by-growth-form-data.csv: Native species growth form dataset sourced from NSW BioNet.
CSVExport_PCT_Benchmarks_Export_*.csv: PCT benchmark attributes sourced from NSW BioNet.


⚖️ License & Data Attribution Code License

The R code and scripts in this repository are available under the MIT License. Data Sources & Attribution

Benchmark datasets and species growth form data are sourced from NSW BioNet (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) license.

Likewise the vegetation integrity concept and calculation method is derived from the NSW Biodiversity Assessment Method (https://www.environment.nsw.gov.au/publications/biodiversity-assessment-method-2020) (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence.

Field observation data processed by this tool originates from user submissions on iNaturalist. The specific licence for the observation data is listed per observation in the data export csv,  in general these are CC-BY-NC
