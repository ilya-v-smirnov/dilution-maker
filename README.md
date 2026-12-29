<img src="docs/logo.png" alt="Lab Dilution Planner logo" width="96" align="right">

# Lab Dilution Planner

[![tests](https://github.com/ilya-v-smirnov/dilution-maker/actions/workflows/tests.yaml/badge.svg)](https://github.com/ilya-v-smirnov/dilution-maker/actions/workflows/tests.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

An R Shiny application that turns concentrations and volumes into
**step-by-step bench instructions** for biological laboratories: single and
multi-step dilutions, mass ↔ molar conversion via molecular weight,
solution preparation from powder, and buffers from your own recipes, with Word
and Excel export.

The output is a ready-to-follow instruction, not just a number:

```
10 µg/ml Antibody in PBS
1.47 µl stock + 0.25 ml PBS | DF: 170x
```

![Single Dilution showing the 170× antibody dilution, warnings and manual precision settings](docs/screenshots/single_dilution.png)

## Contents

- [Features](#features)
- [Installation](#installation)
- [Running the app](#running-the-app)
- [Calculation rules](#calculation-rules)
- [Export](#export)
- [Databases](#databases)
- [Project structure](#project-structure)
- [Tests](#tests)
- [Disclaimer](#disclaimer)
- [License and author](#license-and-author)

## Features

### Single Dilution

Stock → target dilution (C₁V₁ = C₂V₂) for mass (pg/ml – mg/ml) or molar
(pM – M) concentrations. Shows the dilution factor, stock and diluent
volumes, and warnings (small pipetting volumes, very large dilution factors,
impossible dilutions). The stock concentration can be taken from the
**Available stocks** database.

### Multi-Step Planner

Splits a large dilution into equal sequential steps so that no step exceeds
the maximum dilution factor and no transfer is below the minimum pipetting
volume. The number of steps is calculated automatically or set by you
(**Number of steps**, 1 to 10); a warning tells when the automatic plan would
use more steps than you chose. Intermediate volumes are enlarged automatically when the next step
needs more than the preferred volume.

![Multi-Step Planner showing three transfers and the pipette selected for each volume](docs/screenshots/multistep.png)

### MW-Based Preparation

Dilution when the stock and the target are in different kinds of units, e.g.
an antibody stock in mg/ml diluted to nM. The molecular weight comes from the
**Common/Custom proteins** databases or is entered manually.

![MW-Based Preparation converting a 2 mg/ml dextran stock to a 50 nM solution](docs/screenshots/mw_based.png)

### Dry Substance

Mass of powder to weigh for a target concentration and volume. Substances
come from the **Common/Custom substances** databases or are entered manually.
Custom substances can record a supplier, purity, catalogue number and
location; the mass to weigh is **corrected for purity** (an empty purity
counts as 100%).

The instruction names the substance and the target, then what to mix, then the
jar to take (supplier, catalogue number, purity, location; empty fields are
skipped, and without any of them the line is left out):

```
NaCl [MW: 58.44] → 1.5 M:
8.85 g + 100 ml Water
-------------------------------------------------
Merck | cat# 1.06404 | purity 99% | shelf 1
```

*Details* shows the same location in its own row, and the mass at 100% purity.

![Dry Substance calculating the mass of 99% pure NaCl from Custom substances for 100 ml of a 1.5 M solution](docs/screenshots/dry_substance.png)

### Series of solutions

In Single Dilution, Multi-Step Planner, MW-Based Preparation and Dry Substance,
**Target concentration** and **Final volume** accept a list of values
separated by commas (a dot is the decimal separator), e.g.
`100, 30, 10, 6, 3`. Every combination target × volume becomes a separate
result, in the order the targets were entered (at most 100 results); *Save to
Memory* saves all of them. If any combination is impossible (e.g. a target
above the stock), nothing is calculated and the error names that combination.

![Three target concentrations and two final volumes produce six results with a totals row](docs/screenshots/series_of_solutions.png)

### Dilution Series

A series of dilutions made from a result already saved to memory (any
tab). Every solution of the series is made from the previous one:

```
Dilution series:
	2) 25 nM: 2 ml + 2 ml cRPMI | DF: 8000x
	3) 12.5 nM: 2 ml + 2 ml cRPMI | DF: 16000x
	4) 6.25 nM: 2 ml + 2 ml cRPMI | DF: 32000x
```

The first volume of a line is taken from the previous solution (the saved
result for line 2); DF is counted from the original stock. Two ways to define
the series:

- **Fixed dilution factor** – dilution factor (whole or fractional), number of
  dilutions and the *remaining volume*: what is left of every solution after
  the next one is taken from it. All solutions get the same volumes (take
  remaining ÷ (factor − 1), add the remaining volume of diluent);
  concentrations are given in the units of the saved result.
- **Target concentrations** – decreasing concentrations (e.g. `30, 10, 6, 3`)
  and a *minimum remaining volume*. Volumes are calculated backwards from the
  last solution (which is just the minimum volume), so every solution leaves
  at least that volume.

The series needs the saved result to hold enough solution for the first
transfer plus the remaining volume; otherwise nothing is calculated. When
the saved solution is only an intermediate, tick **Ignore insufficient stock
volume**: the remaining volume is then not required (a warning is kept), but
the transfer to dilution 2 must still fit into the prepared volume.
The app checks each transfer using the rounded volumes in the instructions.
It blocks transfers that exceed the available volume and warns if rounding
leaves less than the requested amount. The Details table shows the resulting
totals and remaining volumes.

![Dilution Series starting from 50 nM dextran and showing transfers and remaining volumes for three twofold dilutions](docs/screenshots/dilution_series.png)

*Save to Result* adds the series to the saved
result, in its own section of Saved Results (saving again replaces it;
*Remove series* there removes it). The series is part of the result in Word
(header Calibri 12 pt bold, dilutions Calibri Light 14 pt, both indented with
a tab) and Excel export, and its diluent counts in the reagent consumption.

### Volume Precision

Single Dilution, Multi-Step Planner, MW-Based Preparation and Dilution Series share a
*Volume Precision* panel:

- **Pipette-based** (default): each volume is rounded to the increment of the
  best-matching enabled pipette of the selected pipette group; the pipette
  name can be shown in the instruction, e.g. `58.8 µl (P100)`.
- **Manual**: volumes are rounded to a chosen number of significant figures
  (separately for stock and diluent).

The first time you use any control of one of these tabs in a session (type
in a field, open a list, tick a box, press a button), that action is held back
and a dialog asks for the precision mode and the pipette group (or the
significant figures) first, so the rounding is always chosen deliberately and
never left at the default by accident. Each tab keeps its own choice; after it
is made the tab works as usual, and the choice can still be changed in the
panel. **Clear** keeps the selected precision settings. The dialog is filled
in with the tab's precision from **Settings**, so it can simply be accepted
with **Apply**, and it can be switched off there for each tab separately; the
tab then starts with that precision without asking.

![Volume precision dialog with separate settings for stock and diluent](docs/screenshots/precision.png)

### Buffers & Solutions

Prepares a ready recipe (see *Buffer recipes* below) for the bench. Choose the
group and the recipe, then set what the recipe leaves open:

- **final volume**, **concentration factor** and **pH**: discrete values of the
  recipe are offered as a list, a range as a number with a step of 0.1;
- **reagent for every component**: powders from the Common/Custom substances
  (e.g. of different purity), liquid stocks, or an acceptable alternative such
  as another hydrate, which replaces the substance mole for mole. A component
  that is itself a recipe can be taken from Liquid stocks or prepared first;
- **solvent** (when it is e.g. PBS): ready to use, diluted from a concentrated
  liquid stock, or prepared from its own recipe.

The app calculates the masses (corrected for purity, can be switched off) and
volumes and writes the steps in the order of the recipe:

```
HBS-EP+, 1x, pH 7.4, 1 L
1. Start with about 800 ml Milli-Q water
2. Add and dissolve:
   - 2.38 g HEPES (10 mM), free acid
   - 8.77 g NaCl (150 mM)
   - 1.12 g EDTA disodium dihydrate (3 mM)
   - 5 ml Sodium azide, 10% w/v solution (0.05% w/v)
3. Adjust pH to 7.4 with NaOH
4. Add:
   - 0.5 ml Tween-20 (0.05% v/v), P20
5. Bring to 1 L with Milli-Q water
```

With **My reagents** the instruction ends with a checklist of the reagents to
collect: an empty box and everything Custom substances holds about each one
(also in Saved Results and in the exports):

```
Reagents to collect:
☐ HEPES | Sigma | purity 99.5% | cat# H3375 | MW 238.3 | location: shelf 3
☐ Sodium azide, 10% w/v solution
```

If a molecular weight is missing, a field to enter it appears; save the
substance in Custom substances to keep it. **General recipe** ignores the
databases of stocks and purities and gives the amounts of pure substances.
*Save to Memory* adds the result to Saved Results.

![Buffers & Solutions preparing 1 L of HBS-EP+ with a reagent chosen for every component and a checklist of reagents to collect](docs/screenshots/buffers.png)

### Buffer recipes

Recipes of buffers and other multi-component solutions, kept in user-made
groups (e.g. *Biacore buffers*, *Cell culture*). They are written
and edited in the **Databases** tab (section *Buffer recipes*): create,
rename or delete groups; create, clone or delete recipes; and build the
ordered list of steps of each recipe:

- **Component**: substance (names come from Dry substances, Liquid stocks and
  other recipes; another recipe makes a nested recipe), acceptable
  alternatives (e.g. other hydrates), concentration (`M` … `µg/ml`, `% w/v`,
  `% v/v`, `x`, `U/ml`), whether it may be weighed, taken from a liquid stock
  or both, stock solutions to offer besides the powder even when they are not in
  Liquid stocks (e.g. `10% w/v` sodium azide), and whether it scales with the
  concentration factor (untick for components that stay at 1x in a 10x
  concentrate);
- **Starting solvent** (optional): the place where the starting share of the
  solvent is added when it is not the first step, e.g. after weighing
  paraformaldehyde into the beaker;
- **Adjust pH**: a value (`7.4`), a range (`7.2-7.4`) or a set
  (`7.4; 8.0`) to choose from when preparing, with an optional default,
  temperature and titrant;
- **Bring to the final volume** with the recipe's solvent;
- **Action / note**: free text (filter, degas, add after autoclaving, …).

Recipe details hold the default volume and concentration factor, the allowed
factors (one value, a set such as `1; 10` or a range such as `1-10`), solvent
and the share of the final volume to start with (80% by default),
sterilization, storage, source and notes. Steps are saved at once; details
with *Save details*. *Add to Liquid stocks* records the solution made by the recipe
(factor, pH, date, comments), so that other recipes can use it; a recipe with a
single component can be recorded as a stock of that substance (e.g. 10% w/v
sodium azide).

Recipes that come with the app:

| Group | Recipe | Composition |
|---|---|---|
| Biacore buffers | HBS-EP+, HBS-Ca | HEPES-buffered saline with EDTA or CaCl<sub>2</sub>, pH 7.4 |
| | Sodium acetate buffer | 10 mM sodium acetate, pH 4.0, 4.5, 5.0 or 5.5; prepared as 100x or 1x |
| | MES coupling buffer | 10 mM MES, pH 5.0, 5.5 or 6.0; prepared as 100x or 1x |
| Cell culture | Glycine wash buffer | 100 mM glycine, 150 mM NaCl, pH 1.5–3.5 (default 2.0) |
| | FACS buffer | DPBS without Ca/Mg, 0.5% BSA, 2 mM EDTA, 0.05% sodium azide |
| | 3.4% PFA | paraformaldehyde in 1x PBS, pH 7.1–7.2, for cell fixation |
| Western Blotting | 200 mM Sodium orthovanadate stock | activated by boiling, pH 10.0 |
| | 100 mM Sodium pyrophosphate stock | pH 7.6, stored as 1.5 ml aliquots |

Recipes added in a new version of the app also appear in an existing recipe
file, once: your own recipes with the same name are kept, and a built-in
recipe that you change or delete stays that way.

![Recipe editor in the Databases tab with the details and steps of HBS-EP+ and the Add to Liquid stocks panel](docs/screenshots/recipe_editor.png)

### Saved Results

Every calculation can be saved to the session memory. Saved results are
grouped by scenario, can be reordered (Up/Down) or sorted by name, target
concentration and final volume, and exported to Word or Excel.

With **Calculate reagent consumption** (*Display* panel) each result group
ends with the total volume of every stock (or mass of every dry substance)
and of every diluent / solvent. A stock is identified by its name and
concentration. Equivalent concentrations such as 100 mM and 0.1 M count
together under the first label used. Diluent names are matched
case-insensitively. Components are
listed in the order of the results in the group (stocks first), so they
follow manual reordering and sorting. Totals are exact calculated amounts,
without a dead-volume reserve; in a multi-step plan only step 1 uses the
stock, and diluent is summed over all steps.

![Saved Results showing the export destination, saved dextran series and total reagent consumption](docs/screenshots/saved_results.png)

**History panel.** The **History** tab on the right edge of the window (on
every tab) slides out a panel over the page with all saved results, sorted
by the time they were saved (*Newest first* by default, or *Oldest first*;
numbers always follow the order of saving): name, type, target concentration, final volume and
diluent, with a counter per result type and a filter. It is a quick reminder
of what is already saved and what is still to be done. Close it with ✕,
the History tab or Esc.

![History panel listing ten saved results by time with a search field and a badge for the attached series](docs/screenshots/history.png)

### Settings

The **Settings** tab holds the default values of every calculation tab
(concentrations, units, volumes, diluent / solvent, planner and series
parameters) and, for the tabs with a *Volume Precision* panel, the default
precision mode, pipette group, *Show pipette* and significant figures, and
the switch *Ask for volume precision on the first use of this tab*, which turns
the precision dialog of that tab on or off. Press **Save settings** to keep them between
sessions (`data/private/settings.json`); **Restore factory defaults** fills the
form with the built-in values (save to keep them). Fields start with the saved
values when the app opens, and the **Clear** button of each tab restores them
at once; precision defaults and the dialog switches apply the next time the app
is opened.

### Language

The **EN | RU** buttons at the right end of the top bar switch the interface
between English and Russian (Русский). The whole app follows at once: labels,
hints, instructions, warnings, saved results, and the Word and Excel files.
Entered values and saved results are kept, and the app opens in the language
chosen last (`data/private/settings.json`).

Units, substance, recipe and group names, comments and file names stay as they
are. Texts of the built-in buffer recipes are translated in the instructions
until you edit them; the recipe editor always shows the stored text.

### Databases

Molecular weights, available stocks, liquid stocks, buffer recipes and
pipettes are edited inside the app (**Databases** tab) and saved to Excel files (see
[Databases](#databases)). To change an existing entry, select it under *Edit or
Remove Entry* and press **Edit Entry**: a dialog opens with all its fields. If
a renamed substance is still used under its old name in buffer recipes (or a
renamed protein in Available stocks), the app says where to rename it too.

![Pipette database showing the working group, volume ranges, increments and enabled pipettes](docs/screenshots/databases.png)

## Installation

Requirements:

- **R 4.6.x** – the package versions are locked for this R version in
  `renv.lock` ([download R](https://cran.r-project.org/)). With another R
  version the packages may have to be compiled from source, which on Windows
  requires [Rtools](https://cran.r-project.org/bin/windows/Rtools/).
- Optional: [RStudio](https://posit.co/download/rstudio-desktop/).

Get the code (or download the ZIP from GitHub and unpack it):

```bash
git clone https://github.com/ilya-v-smirnov/dilution-maker.git
```

Install the packages once. Open `dilution-maker.Rproj` in RStudio (or start R
in the project folder) and run:

```r
source("setup.R")
```

`setup.R` installs [renv](https://rstudio.github.io/renv/) if needed and
restores the exact package versions from `renv.lock` into a project-private
library; your other R projects are not affected.

## Running the app

- **Windows:** double-click `run_app.bat`. It finds the R version recorded in
  `renv.lock` (or the newest installed R) and opens the app in the browser.
  Close the console window to stop the app.
- **RStudio / R console** (any OS), from the project folder:

  ```r
  source("run_app.R")
  ```

On the first run, missing packages are installed automatically (as in
`setup.R`), and missing database files are created (see
[Databases](#databases)).

## Calculation rules

All calculations use full precision in internal units: g/L for mass
concentrations, mol/L for molar concentrations and L for volumes. Only the
displayed values are rounded.

| Quantity | Formula |
|---|---|
| Dilution factor | DF = C<sub>stock</sub> / C<sub>target</sub> |
| Stock volume | V<sub>stock</sub> = V<sub>final</sub> / DF |
| Diluent volume | V<sub>diluent</sub> = V<sub>final</sub> − V<sub>stock</sub> |
| Mass → molar | C [mol/L] = C [g/L] / MW [g/mol] |
| Molar → mass | C [g/L] = C [mol/L] × MW [g/mol] |
| Liquid stock in a buffer | V<sub>stock</sub> = V<sub>final</sub> × C<sub>target</sub> / C<sub>stock</sub> (converted via MW when needed; 1% w/v = 10 g/L) |
| Mass of powder | m = C × V × MW / (purity / 100); for mass targets m = C × V / (purity / 100) |

**Approximation for large dilutions.** When DF > 150, the stock volume is
negligible and the diluent volume is taken equal to the final volume
(`10 ml / 170 = 58.8 µl stock + 10 ml PBS`). In Single Dilution this can be
switched off; the instruction then shows the exact diluent volume.

**Multi-step planning.** The number of steps is
n = ⌈log(DF<sub>total</sub>) / log(DF<sub>max</sub>)⌉, and every step uses
the same factor DF<sub>total</sub><sup>1/n</sup>. If any transfer would be
below the minimum pipetting volume, a step is added (up to 10 steps). A number
of steps chosen by the user replaces n and is never changed.
Intermediates have the preferred volume (default 500 µl) unless the next step
needs more than it can supply with a 10% reserve; then the volume is
increased to the required amount + 10%,
rounded up to 2 significant figures. In pipette-based mode the minimum
pipetting volume equals the minimum of the smallest enabled pipette.

**Rounding.** Calculated values are displayed with 3 significant figures
without trailing zeros (`58.8 µl`, `0.99 ml`, `170x`); values you enter (target and stock
concentration, MW) are shown as entered. Display units are chosen automatically
(volumes below 100 µl in µl, below 1 L in ml).

**Pipette selection** (pipette-based precision), for a volume V:

1. pipettes whose range covers V → the one with the smallest increment
   (ties: the narrower range);
2. V above every range → the largest pipette (several aspirations);
3. V below every range → the smallest pipette, with a warning;
4. V in a gap between ranges → the nearest smaller pipette, with a warning.

The volume is then rounded to a multiple of that pipette's increment.

**Warnings** are shown (and can be exported) for stock volumes below 2 µl,
1 µl and 0.5 µl, dilution factors above 1000, negative diluent volumes (the
stock is weaker than the target), enlarged intermediates, volumes outside the
enabled pipettes and masses below 1 mg or 1 µg.

## Export

From the **Saved Results** tab:

- **Export All (Word)** – one `.docx` (`lab_instructions_<date>_<time>.docx`)
  with all saved instructions grouped by scenario, optionally with pipette
  names, warnings and the reagent consumption of each group.
- **Excel** – one `.xlsx` per scenario (e.g.
  `dry_substance_preparation_20261114_175300.xlsx`) with the instruction text
  and the input parameters (MW and its source, supplier, purity, catalogue number,
  location, purity-corrected mass, volume precision settings); with reagent consumption
  on, an extra *Reagent consumption* sheet (amounts in µl or mg). Buffers &
  Solutions adds a *Composition* sheet with one row per component.

**Where files are saved.** By default the browser downloads the files
(usually to *Downloads*). With **Choose folder…** (*Save exported files to*)
the files are written straight into a folder of your choice; the folder is
remembered between sessions (`data/private/settings.json`). An existing file
is never overwritten (`name (2).docx`, …). **Open folder** shows the folder,
**Use browser downloads** switches back. The folder dialog opens on the
computer that runs the app, so this is meant for the usual local use.

![Word export of the dextran recipe with its dilution series, warnings and reagent totals](docs/screenshots/word_export.png)

## Databases

Databases are Excel files in the `data/` folder. They are edited from the
**Databases** tab; editing in Excel also works while the app is closed.

```
data/
├── common_substances.xlsx         Common substances  (ships with the app)
├── common_proteins.xlsx           Common proteins    (ships with the app)
└── private/                       your own data – not tracked by git
    ├── custom_substances.xlsx
    ├── custom_proteins.xlsx
    ├── available_stocks.xlsx
    ├── liquid_stocks.xlsx
    ├── buffer_recipes.xlsx
    ├── pipettes.xlsx
    └── settings.json              export folder, language, Settings tab (when saved)
```

Missing files are created when the app starts: Common databases from the
built-in lists, Custom databases, Available stocks and Liquid stocks empty,
Buffer recipes with the built-in ones, Pipettes with a
standard Gilson PIPETMAN set (P2–P1000). Existing files are never
overwritten.

`data/private/` is listed in `.gitignore`, so your reagents, stocks and
pipettes stay on your computer. **Back up this folder yourself.**

| File | Sheet | Columns |
|---|---|---|
| `common_substances.xlsx` | Common substances | `substance`, `MW` |
| `common_proteins.xlsx` | Common proteins | `substance`, `MW` |
| `private/custom_substances.xlsx` | Custom substances | `substance`, `MW`, `supplier`, `purity` (%), `cat`, `location` |
| `private/custom_proteins.xlsx` | Custom proteins | `substance`, `MW` |
| `private/available_stocks.xlsx` | Available stocks | `substance`, `date`, `conc`, `units`, `comments` |
| `private/liquid_stocks.xlsx` | Liquid stocks | `substance`, `conc`, `units`, `solvent`, `pH`, `date`, `comments` |
| `private/buffer_recipes.xlsx` | Groups | `group` (in display order) |
| | Recipes | `recipe`, `group`, `description`, `volume`, `volume_units`, `factor`, `factors`, `solvent`, `start_pct`, `sterilization`, `storage`, `source`, `notes` |
| | Items | `recipe`, `position`, `type` (`component`, `start`, `ph`, `qs`, `action`), `substance`, `alternatives` (separated by `;`), `conc`, `units`, `form` (`both`, `dry`, `liquid`), `solutions` (separated by `;`), `scales`, `ph_targets`, `ph_default`, `ph_temp`, `titrant`, `text` |
| | Built-in | `recipe` (built-in recipes the file has already received) |
| `private/pipettes.xlsx` | Pipettes | `group`, `name`, `min_volume`, `max_volume`, `increment` (µl), `enabled` |
| | Groups | `group` (pipette groups in creation order) |

MW is in Da (g/mol). Stock `units` are any of the app's concentration units
(e.g. `mg/ml`, `µM`). A stock is matched to a protein by its `substance` name.
`location` says where a custom substance is kept.

**Liquid stocks** are reagent stock solutions made in the lab (e.g. 10% w/v
sodium azide, 0.5 M EDTA pH 8.0), kept apart from the protein Available
stocks. Their `units` are `M`, `mM`, `µM`, `mg/ml`, `µg/ml`, `% w/v`, `% v/v`,
`x` or `U/ml`; `pH`, `date` and `comments` (e.g. where the stock is kept) are
optional. Give a stock the same `substance` name as in Dry substances, so that
buffer recipes can find it.

> **Updating an older copy.** Versions before November 2026 kept all
> databases in `data/molecular_weights_*.xlsx`, `data/available_stocks.xlsx`
> and `data/pipettes.xlsx`, tracked by git. A `git pull` into such a copy
> deletes these files. Copy them somewhere safe first, then move their custom
> sheets, stocks and pipettes into the files in `data/private/`.

## Project structure

```
app.R                     UI and server: tabs and databases
R/
├── unit_conversion.R     units ↔ internal units
├── dilution_calculations.R   single-step dilution
├── dilution_planner.R    multi-step planner
├── dilution_series.R     dilution series from a saved result
├── molarity_calculations.R   MW conversion, dry substance (purity)
├── pipettes.R            pipette database, selection and rounding
├── formatting.R          significant figures, display units
├── validation.R          input checks and warnings
├── mw_database.R         database files: load, save, create missing
├── liquid_stocks.R       Liquid stocks database (reagent stock solutions)
├── buffer_recipes.R      buffer recipes: groups, recipes, steps
├── buffer_preparation.R  amounts and instructions for a buffer recipe
├── memory_manager.R      saved results, ordering and sorting
├── export_folder.R       export folder: settings, folder dialog
├── series_input.R        lists of targets / volumes (series of results)
├── i18n.R                interface languages: tr(), EN | RU buttons
├── reagent_consumption.R totals per stock / diluent of a result group
└── ui_*.R                one Shiny module per tab (+ volume precision panel,
                          history panel; ui_settings.R: Settings tab and
                          default values of the tabs)
translations/ru.json      Russian texts ("English": "Russian")
data/                     databases (see above)
www/                      logo and favicons (served by Shiny)
tests/testthat/           test suite
setup.R, run_app.R        install packages, start the app
run_app.bat               Windows launcher (uses tools/find_rscript.ps1)
run_tests.R               run the test suite
renv.lock                 locked package versions
```

Each calculation returns the same result structure (scenario type, solution
name, instruction text, input and normalized parameters, steps, warnings,
technical metadata), which is used for display, memory, and export.

English texts are written in the code; texts made by the server go through
`tr()`, the static page is translated in the browser. After adding or changing
a text, add it to `translations/ru.json` (a test lists what is missing). For
another language, add `translations/<code>.json` and an entry in `LANGUAGES`
(`R/i18n.R`).

## Tests

The `tests/testthat` suite covers unit conversion, formatting,
all calculation scenarios with hand-calculated reference values, pipette
selection, series input, reagent consumption, saved results, database
files, Word/Excel export, completeness of the translation, and every tab
through `shiny::testServer`. Tests run in temporary folders and never modify
`data/`.

```r
source("run_tests.R")
```

The suite also runs on GitHub Actions on every push to `main`.

## Disclaimer

The app is a planning aid. Check calculated amounts before use, especially
for critical reagents, and verify molecular weights, purities and stock
concentrations against the manufacturer's documentation. The software is
provided "as is", without warranty of any kind (see [LICENSE](LICENSE)).

## License and author

Released under the [MIT License](LICENSE).

Ilya Smirnov — <smirnov.iv.mail@gmail.com>
