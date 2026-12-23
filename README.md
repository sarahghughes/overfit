# Overfit

Case files on AI claims. My final portfolio for DCS 105 (Calling Bull) at Bates College.

**Live site:** https://sarahghughes.github.io/overfit/

## The idea

Overfitting is when a model bends so hard to hit every data point that it misses what's really going on. AI claims do the same thing. I took three of them, one hyping AI, one fearing it, and one blaming it for hurting the planet, and checked each against real data. All three started with real numbers and told a bigger story than those numbers could hold. The honest version was always smaller and more boring, but it was never zero.

## The cases

| Case | The claim | Verdict |
|---|---|---|
| [01 Hype](https://sarahghughes.github.io/overfit/cases/01.html) | Each new OpenAI model is a big leap at fixing bugs | **Bull.** The gains are 2 to 8 points. A cut-off axis draws them almost 12 times bigger. |
| [02 Fear](https://sarahghughes.github.io/overfit/cases/02.html) | Entry-level hiring dried up after ChatGPT | **Partly true.** Young jobs in AI-exposed industries fell about 10% relative to older workers, but hiring fell for everyone and the gap started opening around 2020. |
| [03 Backlash](https://sarahghughes.github.io/overfit/cases/03.html) | ChatGPT uses 39 million gallons of water a day | **Mostly bull.** The researcher's updated estimate puts it closer to 10 to 20 million. |

## What's in the repo

```
docs/                  the website, published with GitHub Pages
analysis/01-hype/      scores from OpenAI's slides and the chart rebuild
analysis/02-fear/      hiring and jobs data by age group and the comparison
analysis/03-backlash/  water estimates, prompt counts, the math and the flyer log
```

`analysis/03-backlash/carousel/` is an early draft of the public refutation that I never posted. The printed flyer replaced it.

## Remaking the charts

You need R with `ggplot2`, `patchwork` and `systemfonts`.

```r
install.packages(c("ggplot2", "patchwork", "systemfonts"))
```

Run each script from inside its own folder. The charts save to `docs/assets/img/` and replace the ones already there.

```bash
cd analysis/01-hype && Rscript patchbench_rebuild.R
cd ../02-fear && Rscript hiring_rebuild.R
cd ../03-backlash && Rscript water_math.R
```

The first step of case 02 builds its summary file from the data behind [my senior thesis](docs/assets/files/thesis.pdf). That data isn't in this repo. Without it, the script uses the saved CSVs and still makes both charts.

## Data

- **Case 01** uses scores copied off the slides in OpenAI's "Cyber at the Frontier" keynote (November 12, 2026).
- **Case 02** uses the Census Bureau's Quarterly Workforce Indicators and the AI exposure score from Felten, Raj and Seamans (2021).
- **Case 03** uses published water-per-prompt estimates and prompt counts, each with its source listed in the CSV.

Full source lists are at the bottom of each case page.

## Credits

Made by Sarah Hughes for DCS 105, Calling Bull, at Bates College in fall 2026.
