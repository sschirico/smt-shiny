<!-- The app's Start here step and the package article "How the app works" both read this file. The app finds sections by their "## " heading, so keep the headings as they are. -->

## What FLicc does
**FLicc** estimates the **spawning potential ratio (SPR)** of a stock from length compositions of the catch and life history. SPR is the spawning biomass per recruit under current fishing relative to that without fishing: 100% means an unfished stock, 0% a stock with no spawning output left. SPR levels of 30–50%, most often 40%, are common proxies for MSY-based targets, so SPR can serve as the basis for advice where catch and abundance indices are lacking.

FLicc is an equilibrium **length-interval catch curve**. It follows fish as they grow through successive length classes under natural and fishing mortality and fits the expected catch at length to the observed length composition. Because the time a fish spends in each length class follows from its growth, the length composition tells the model how large fishing mortality is relative to natural mortality. LBSPR, LBB and fishblicc are special cases of FLicc. FLicc adds the structure that many real data sets carry:

- **several gears**, each with its own selectivity (logistic or dome-shaped), linked by their shares of the catch;
- **several years**, fitted jointly with a random walk in fishing mortality and shared selectivity;
- **sex structure** and **growth estimated from age–length keys**;
- alternative growth-variability models, likelihoods, ensembles and residual and convergence diagnostics.

FLicc is an R package built on TMB and FLR, so its results (FLStock, FLBRP) can go straight into management strategy evaluation.

## The app
The app runs FLicc step by step: load the length data, enter life history, choose selectivity and catch shares, run the model, check the fit, compare runs and read stock status and length-based indicators. Every step calls an FLicc function, so a run in the app can be repeated in a script (see the user guide article on the app's website).

The app covers multi-gear, multi-year fits with growth-type groups or gamma-distributed L∞ and the three observation models. Sexed data and age–length keys are available in FLicc scripts (see the FLicc user guide) but not yet in the app.

Steps marked * in the left panel are required; all others are optional.

| Step | What happens |
|---|---|
| 1 Setup * | load length data; life history; selectivity and catch share by gear; model options |
| 2 Explore data | sample sizes, effective sample size, largest fish, trimming lengths |
| Run model | fit the model and save the run (up to six) |
| 3 Model results * | SPR by year, fits to the length compositions, residuals, convergence |
| 4 Compare models | runs side by side; combine runs (ensembles) or gears |
| 5 Selectivity (advanced) | refit with other selectivity shapes; dome sensitivity |
| 6 Test assumptions (advanced) | growth model, observation model and L∞ |
| 7 Management * | F relative to the SPR target, yield and biomass |
| 8 Indicators | length-based indicators alongside the model |
| Download results | one zip file with the settings, model results, management results and indicators of a chosen run |

## Assumptions
FLicc makes specific assumptions about the data, the stock and the fisheries targeting the stock. It is important to be aware of these assumptions and, thus, the limitations of the results.

- **Representative length measurements.** The samples represent the length distribution of the catch of each gear. Where several gears are used, gear shares of the catch must come from catch or landings, not from the number of fish measured.
- **Equilibrium conditions.** Within each year the stock is assumed to be in a steady state under that year's fishing pressure. Fishing mortality may change from year to year, but the model does not follow cohorts through time.
- **Density dependence.** Growth and maturity do not depend on density. Reference points come from a per-recruit model, so no stock-recruitment relationship is assumed for SPR. Yield and biomass relative to MSY do depend on steepness.
- **Life-history values treated as known.** Growth, natural mortality and maturity values are taken as given, so the 95% interval does not include any error in them. Alternative values can be tested in the app.
- **Somatic growth follows von Bertalanffy.** Growth of individuals in length follows the von Bertalanffy equation, with variation among individuals described by growth-type groups or a gamma distribution of L∞.
- **Selectivity is estimated, not observed.** Selectivity of each gear follows a chosen shape and is estimated from the length data, so different shapes can give different results.
- **Closed population.** There is no immigration or emigration.

## Workflow
1. Click **1 Setup** in the left panel.
2. On the **Data** tab, upload a length-frequency file (one row per length bin, year and gear) or tick **Use example data**, which also fills in the alfonsino life-history values and catch shares. Loading new data resets the app and clears saved runs. The reader also takes FLOSS exports, wide tables and `.rds` files holding `FLQuants`, and says what it converted. If the file holds more than one species, the app asks which species to use and loads only its data.
3. On the **Life history** tab, either load a life-history file (for example one written by FLOSS) or enter L∞, k, M, L50 and the length–weight parameters by hand, and choose a natural mortality model. Values loaded from a file can still be changed by hand. The boxes start blank unless the example data are ticked, so no values are assumed for a species.
4. On the **Fishery** tab, set the selectivity shape and the share of catch for each gear, in the order of the data file. Optionally review the **Model options** tab.
5. Optionally use **2 Explore data** to check sample sizes, set effective sample sizes, find the largest fish, or trim lengths.
6. Name the run in the left panel and press **Run model**.
7. Check the fit under **3 Model results**: convergence, fitted compared with observed length compositions, and residuals. A well-fitting model can still be wrong if the data or assumptions are.
8. Optionally change one setting at a time and run again, then use **4 Compare models** to see how far the answer moves. Up to six runs are kept. **5 Selectivity** and **6 Test assumptions** refit the model under other assumptions; the Combine runs and Combine gears tabs show the spread across runs or the effect of merging gears.
9. Read **7 Management** and **8 Indicators** alongside other evidence, never alone.
10. Download tables (**Download CSV**) and plots (**Download PNG**) with the buttons beside each result. To keep everything for one model, open **Download results**, choose the run, and download the zip file.
11. **Start over** asks for confirmation, then empties the data, the life-history values, the catch shares and every saved run, and resets all settings to their defaults.

Error messages may show in place of figures where an error has occurred.

## Data format
Upload one csv file in long format: one row per length bin, year and gear.

| Column | Content |
|---|---|
| len | lower edge of the length bin, in cm (a `len_mm` column is converted) |
| year | the year of the sample |
| gear | a name for each gear (`qname`, `fleet` or `source` also work) |
| count | number of fish measured in the bin (`n`, `data` or `freq` also work) |

Other columns (for example `season` or `area`) are summed over, with a message. A file with several species needs a `species` column: the app then asks which species to use. `fliccapp_templates()` copies the blank templates, and the FLOSS example files when they are included, to a folder.

## References
- Froese, R., Winker, H., Coro, G., Demirel, N., Tsikliras, A. C., Dimarchopoulou, D., Scarcella, G., Probst, W. N., Dureuil, M., Pauly, D. (2018). A new approach for estimating stock status from length frequency data. *ICES Journal of Marine Science* 75: 2004–2015.
- Hordyk, A., Ono, K., Valencia, S., Loneragan, N., Prince, J. (2015). A novel length-based empirical estimation method of spawning potential ratio (SPR), and tests of its performance, for small-scale, data-poor fisheries. *ICES Journal of Marine Science* 72: 217–231.
- Medley, P. A. H. (2025). A new Bayesian catch curve stock assessment model for the analysis of length data from multi-gear fisheries. *ICES Journal of Marine Science* 82: fsaf224. <https://doi.org/10.1093/icesjms/fsaf224>
- Winker, H., Cope, J. M., Kell, L. T., Amoroso, R. O., Pons, M., Sharma, R., Chirico, S., et al. (in prep.). FLicc: a versatile tool for integrated catch curve analysis.
