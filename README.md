# Doorstep Ecology VI Score Calculator

An R-based tool designed to calculate Vegetation Integrity (VI) scores from digitally vouchered (iNaturalist) plant records, aligned with the NSW Biodiversity Assessment Method (BAM).

> The instructions below assume familiarity with the NSW BAM and iNaturalist. The tool runs in R, and is designed to be friendly for non-programmers. For updates or support contact doorstepecology@gmail.com

---

## 🌿 How it works (in brief)

1. Visit an area with native plants in it and make observations using iNaturalist.
2. Fill out observation fields on iNat which relate to VI sub-components.
3. Run the `calculate_vi()` function in R.

When you run calculate_vi(), the output is saved in the R working directory, and also opens in your browser.


The output resembles a BAM survey sheet with VI calculations filled out, hyperlinked to all of the iNaturalist records involved. Like a well organised index to a digital photo album.

This tool is made with monitoring and collaborative restoration in mind; making it easy to communicate VI measurements to volunteer groups, clients, bush regen crews, and anyone else. 

For many, a list of latin names makes for very dry reading - but an interactive collection of plant pictures to click through and explore is thoroughly interesting. With this tool, any stakeholder with a smartphone can help monitor a site and build the shared photographic library of it.

---

## 🔍 Demonstration data

 Sample outputs are in the GitHub repo, download them to make the links clickable.

To see how the tool works, there are 3 demonstration sites set up on iNaturalist:

- **"AA full floristics"**: data from a residential property in Wollongong, where as best we could we made verifiable (photographed) iNat obs of every species (both native and introduced). The true location of the data has been obscured to protect privacy.
- **"TG"**: data from a natives-focused survey of a residential property in Sydney (inner west), where many of the plants were cultivated and already well known to the client. Consequently we did not take the time photographing every species on this property (only the spontaneous natives), but we did use iNaturalist to store a record of the presence and VI component attributes for all the native plants. As above, the true locations have been obscured.
- **"Robert Cram Park SW corner"**: public data from a natives-focused survey of the corner of a suburban park.

To try them out in R, run the script from source, then type `calculate_vi()` in the console and hit enter. R will ask for the observation field which holds your sites: use "Doorstep Ecology Virtual Herbaria". It will then ask for a site to calculate VI for: enter your choice of "AA full floristics", "TG", or "Robert Cram Park SW corner". Enjoy!

---

## 🥾 Setting up

To run this for your own sites, you will need:

- **R on your computer**,  To set up create a project for in R and define a working directory, then save "VI scores from iNaturalist Script.R" to it. Open the script in R and run it from source. You will also need the packages `tidyverse`, `APCalign`, and `httr2` installed if you don't have them already.
- **An iNaturalist account**, and using this, create an observation field at https://www.inaturalist.org/observation_fields/new to link your sites. Set the allowed values for this observation field to your site IDs.
- **An internet connection and a web browser.** The tool gets fresh information from NSW SEED, iNaturalist, and Github each time it runs.

 Although there is no limit, using R and setting up only *needs* to be done by one person associated with a site. After this, anyone can add to the data for a site, all of the iNaturalist data is gathered and processed each time someone gets a new output from R.

---

## 📸 Data entry and settings

The tool is designed so that all of the VI component data entry for a site is done through iNaturalist. Basically, you take pictures on the site using the iNaturalist app, and tag these with the measurement* data needed to calculate a vegetation integrity score. The tool in R does the rest. 

1. Choose a 20mx20m area, make an iNaturalist observation for one plant from every native species you can find in that area. 
2. For each observation, select your site ID (plot ID) in the observation field you made when setting up (as above). For example, the site ID "AA full floristics" in the obs field "Doorstep Ecology Virtual Herbaria". (Tip: on iNaturalist in a browser, you can fill out all of these once with the batch edit tool, no need to go piecemeal through the obs)
3. For all native plants in the 20mx20m area, fill out the field "Doorstep Ecology VI data; foliage cover". This records your estimates of how much of the 20mx20m area is covered by any attached plant material from each native species, as a percentage. Round to the nearest 0.1 for small plants with less than 2mx2m of cover (0.1 is about a 60cm by 60cm square). For plants with cover between about 2mx2m and 4.5mx4.5m (1% to 5%) round to the nearest 1%. For plants with a lot of cover, round to the nearest 5%. I find it helpful to think about the cover relative to things I know well; the size of rulers, the size of my car, the size of a particular room in my home.
3. For all **native trees** in the 20m x 50m area, make an observation at least once for each tree size class present, and once for each large tree. For all of these, fill out the field "Doorstep Ecology VI data; Tree stem size class (dbh)"
   
### The anchor observation

There are 2 observation fields which only need data entered for a single observation each survey (I usually use the largest tree). This observation is referred to as the "anchor observation". The anchor obs holds the information that R treats as applying to the whole 20m x 50m area. The two essential fields are:

1. "Doorstep Ecology VI data; Log length (m)"
2. "Doorstep Ecology VI data; Litter cover"

Put in values for those fields, and you are finished! Above is all the data entry needed to get a VI score. 

Survey notes relating to the site visit overall are best attached to the anchor obs too. 



*For detailed and explicit instructions on how to take the above measurements, the full method is in the BAM at Chapter 4: https://www.environment.nsw.gov.au/topics/animals-and-plants/biodiversity-offsets-scheme/about/biodiversity-assessment-method The BAM operation manual may also be helpful: https://www.environment.nsw.gov.au/publications/biodiversity-assessment-method-2020-operational-manual-stage-1 


**Note about PCTs the tool uses** 
A VI score compares a sites values to the values of benchmark sites for similar plant communities. By default, the tool uses the NSW government (extant or presumed pre-1750 maps) to decide which plant community type (PCT) should be used in the VI calculation, and it does this using the publicly visible location of the anchor observation  - so the PCT will probably be incorrect if the public location of the site is obscured for privacy, or if the government modelling is inaccurate. In these situations, you can manually add the right PCT by filling out the field "Doorstep Ecology VI data; chosen PCT" for your anchor observation. You may find the website "trees near me" convenient to check which plant community to use. 


**Sometimes the tool does not know which growth form group a plant is, and will ask you to choose**
To calculate VI, the data for different growth-form groups of plants (e.g. trees, shrubs, ferns, etc.) are added together and compared to benchmark values (so sites from plant communities that naturally have a lot of, say ferns (e.g. a rainforest) are compared against the value for ferns from benchmark rainforest sites. To do this, the tool will assign growth-form groups automatically first using a list published by the DCCEEW (a copy of the file is hosted on GitHub: the bionet-native-species-by-growth-form-data.csv), but occasionally a match cannot be found (usually due to taxonomic misalignment). In this situation the tool will check for matches using synonyms from the Australian Plant Census list, then try to match from a list I maintain which is downloaded when you first run the script (bespoke_growth_forms.csv on GitHub). If no match can be found after all of that, you may be asked to assign a growth-form manually. This usually only takes a minute, and the assignment you use is saved in your workspace for your own future use. If you end up doing this for more than 10 species, please consider emailing me a copy of bespoke_growth_forms.csv as it exists in your R workspace; I'll update the communal bespoke_growth_forms.csv with the unmatched species you found and assigned.

**A setting for handling horticulturally propagated vegetation on restoration sites** 
When you run calculate_vi(), the tool has an option to calculate the VI to include only spontaneous (naturally self-propagating) species in the species richness VI component. Having this switched on is recommended for sites where restoration is the goal, as in this context we need the VI to reflect the diversity of naturally occurring plants. (Without this, the natives section at a Bunnings might score above 100% when compared to the species richness benchmarks, but the remnant biodiversity actually at the Bunnings might be limited to a handful of little groundcovers in the footpaths and carpark). When we "restore" a degraded site, we may want the currently surviving flora and fauna to continue to exist and complete their lifecycles, we may not intend to replace these with plantings, and we might want to avoid changing the management regime to one less suitable to the surviving remnant flora. The tool has a "restoration" setting, designed for measuring VI on sites where management is aimed towards these kinds of goals. For the restoration setting to work, plantings need to be marked as "cultivated" in iNaturalist. 

**Please note:** the tool does not currently support VI calculation for non-woody PCT's

---
 
## 🌳 To calculate_VI()

1. Open and run the script in R (hit "Source" on the top right of the code editor).
2. Type `calculate_vi()` in the console and hit enter, then follow the small number of prompts. It will ask which observation field you are using to define your sites, then which site to score. On occasion it may ask for clarification about the growth-form group which applies to a plant.
3. Wait a few seconds to a minute. The time depends on how fast the servers at NSW SEED, iNaturalist and Github respond.
4. Your results will open in a browser and be saved in the working directory.
5. Enjoy, and remember that the output is made for sharing. Getting a pdf is easiest from the browser printer.


---

## 🌱 On-going monitoring

Anyone can make new observations for the site at any time, and you can adjust the measurements for the plot at any later date. The tool is designed so that you do not have to create new observations of every plant each time the VI components are updated, you can just update the obs field. And anyone from the team can find a new species on the site and add it in. Every time you run `calculate_vi()`, the latest dat is pulled from the iNat API. 

Where VI data is entered repeatedly for the same species, or when there is more than one anchor observation, the R script uses the data associated with the most recent observation.

If a plant doubles in size - increase the % cover score for it, if a plant disappears, put the cover score at 0 (it will still appear in your natives species list this way, it just won't be counted towards the vegetation integrity score).

You can print out the last result to use as a pre-filled survey sheet too. This can make updating the cover scores much faster.

Whilst you do not need to make new observations of every plant to get an updated VI score, I recommend adopting a convention of creating new anchor observation (an observation with the log length and litter cover fields filled out) each time you revisit the plot. Doing so means that the date of the anchor observation is always the date your VI score components were last reviewed on-site.


---

## ⚖️ Licence & Data Attribution

### Code Licence

The R code and scripts in this repository are available under the MIT License. The tool was conceived of and built by Samuel Cooper from Doorstep Ecology, with R code written largely by Claude from Anthropic.

The tool is tested and the logic worked through by one human volunteer (Samuel - me!). I've made sure that the tool returns VI values which match the BAM-c for the test sites, but I am certain there are still *plenty* of bugs to be found and improvements which could be made. Please get in touch if you use this tool and encounter problems (or enjoy it!)

### Data Source Attribution

Benchmark datasets and species growth form data are sourced from NSW BioNet (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence. These are:

- `bionet-native-species-by-growth-form-data.csv`: native species growth form dataset sourced from NSW BioNet.
- `CSVExport_PCT_Benchmarks_Export_*.csv`: PCT benchmark attributes sourced from NSW BioNet.

Likewise, the vegetation integrity concept and calculation method is derived from the [NSW Biodiversity Assessment Method](https://www.environment.nsw.gov.au/publications/biodiversity-assessment-method-2020) (NSW Department of Climate Change, Energy, the Environment and Water) and used under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence.

Field observation data processed by this tool originates from user submissions on iNaturalist. The specific licence for these is set by the user in their settings.

---

## ⚠️ Liability

No liability is accepted and no promises about the accuracy of the outputs are made This tool cannot be used instead of the BAM-c in situations where the latter is legally required.


