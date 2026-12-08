# Doorstep Ecology VI Score Calculator

An R-based tool designed to calculate Vegetation Integrity (VI) scores from digitally vouchered (iNaturalist) plant records, aligned with the NSW Biodiversity Assessment Method (BAM).

> The instructions below assume familiarity with the NSW BAM and iNaturalist. The tool runs in R, and is designed to be friendly for non-programmers. For updates or support contact doorstepecology@gmail.com

---

## 🌿 How it works (in brief)

1. Visit an area with native plants in it and make observations using iNaturalist.
2. Fill out observation fields on iNat which relate to VI sub-components.
3. Run the `calculate_vi()` function in R.

The output is an HTML file which resembles a survey sheet, hyperlinked to the voucher records. Like a well organised index to a digital photo album, with a VI calculation at the end. When you run calculate_vi(), the output is saved in the R working directory, and should also open in your browser (where it can be saved as a pdf).

This tool is made with ongoing monitoring and collaborative restoration in mind; making it easy to communicate VI measurements to volunteer groups, clients, bush regen crews, and anyone else. 
For many, a list of latin names makes for very dry reading - but an interactive collection of plant pictures is thoroughly interesting. This tool means anyone with access to the site can help build the VI data through taking their own pictures.

---

## 🔍 Demonstration data

To see how the tool works without the legwork, there are 3 demo sites:

- **"AA full floristics"**: data from a residential property in Wollongong, where as best we could we made verifiable (photographed) iNat obs of every species (both native and introduced). The true location of the data has been obscured to protect privacy.
- **"TG"**: data from a natives-focused survey of a residential property in Sydney (inner west), where many of the plants were cultivated and already well known to the client. Consequently we did not take the time photographing every species on this property (only the spontaneous natives), but we did use iNaturalist to store a record of the presence and VI component attributes for all the native plants. As above, the true locations have been obscured.
- **"Robert Cram Park SW corner"**: public data from a natives-focused survey of the corner of a suburban park.

To try them, run the script from source in R (with the packages below, ignore any parsing issues flagged), then type `calculate_vi()` in the R console and hit enter. It will ask for the observation field which holds your sites: use "Doorstep Ecology Virtual Herbaria". It will then ask for a site to calculate VI for: take your pick from "AA full floristics", "TG", or "Robert Cram Park SW corner", type one of those names and hit enter. Enjoy!

---

## 🥾 Setting up to use it yourself

You will need:

- **R on your computer**, with the packages `tidyverse`, `APCalign`, and `httr2` installed.
  To set up in R: create a project in R and define a working directory, then save the script from Github to it.
- **An iNaturalist account**, and using this, create an observation field at https://www.inaturalist.org/observation_fields/new to link your sites. Set the allowed values for this observation field to your site IDs.
- **An internet connection and a web browser.** The tool gets fresh information from NSW SEED, iNaturalist, and Github each time it runs.

---

## 📸 Data entry

1. Make plant observations in iNaturalist like usual in your site.
2. For each observation, select your site ID (plot ID) in the observation field you made. For example, the site ID "AA full floristics" in the obs field "Doorstep Ecology Virtual Herbaria". (Tip: there is no need to do this piecemeal; you can fill out all the obs at once with the iNat batch edit tool.)
3. Fill out the field "Doorstep Ecology VI data; foliage cover" for **native plants** in a 20m x 20m area.
4. Fill out the field "Doorstep Ecology VI data; Tree stem size class (dbh)" for observations of species which are trees in a 20m x 50m area.

### The anchor observation

There are 2 observation fields which only need data entered for a single plant (I usually use the largest tree). This observation is referred to as the "anchor observation", and holds the information that R treats as applying to the whole 20m x 50m area. These two fields are:

1. "Doorstep Ecology VI data; Log length (m)"
2. "Doorstep Ecology VI data; Litter cover"

And voila! Above is all the data entry needed to be added to iNat obs to get a VI score from them.

> **Note:** the R function defaults to using the SVTM PCT at the location of the anchor observation. This will likely be the wrong PCT if the anchor observation's location data is obscured, or if the SVTM model is inaccurate. You can override this (i.e. choose your own PCT) by adding the PCT code to your anchor observation using the field "Doorstep Ecology VI data; chosen PCT".

---

## 🌳 To calculate VI

1. Open and run the script in R (hit "Source" on the top right of the code editor).
2. Type `calculate_vi()` in the console and hit enter, then follow the small number of prompts. It will ask which observation field you are using to define your sites (press Enter to keep the one you used last), then which site to score, and on occasion it may ask for clarification about the growth-form group which applies to a plant.
3. Wait a few seconds to a minute. The time depends on how fast the servers at NSW SEED, iNaturalist and Github respond.
4. Your results will open in a browser and be saved in the working directory.
5. Enjoy and share!

---

## 🌱 On-going monitoring

Anyone can make new observations for the site at any time, and you can adjust the data for the plot at any later date. The tool is designed so that you do not have to create new observations of every plant each time the VI components are updated, just update these in the obs field. Every time you run `calculate_vi()`, the latest data is pulled from the iNat API. 

For a plot you revisit, you can print out the last result to use as a pre-filled survey sheet too - it is made with space for this.

Where VI data is entered repeatedly for the same species, or when it looks like there could be more than one anchor observation, the R script uses the data associated with the more recent observation.

Whilst you do not need to make new observations of every plant to get an updated VI score, I recommend adopting a convention of creating new obs for the anchor plant each time, only changing the log length and litter cover values when this happens. Doing so means that the date of the anchor observation is always the date your VI score components were last reviewed on-site.


---

## ⚖️ Licence & Data Attribution

### Code Licence

The R code and scripts in this repository are available under the MIT License. The tool was conceived of and built by Samuel Cooper from Doorstep Ecology, with R code written largely by Claude from Anthropic.

### Data Source Attribution

Benchmark datasets and species growth form data are sourced from NSW BioNet (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence. These are:

- `bionet-native-species-by-growth-form-data.csv`: native species growth form dataset sourced from NSW BioNet.
- `CSVExport_PCT_Benchmarks_Export_*.csv`: PCT benchmark attributes sourced from NSW BioNet.

Likewise, the vegetation integrity concept and calculation method is derived from the [NSW Biodiversity Assessment Method](https://www.environment.nsw.gov.au/publications/biodiversity-assessment-method-2020) (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence.

Field observation data processed by this tool originates from user submissions on iNaturalist. The specific licence for these is set by the user in their settings.

---

## ⚠️ Liability

No liability is accepted and no promises about the accuracy of the outputs are made. This tool cannot be used instead of the BAM-c in situations where the latter is legally required.
