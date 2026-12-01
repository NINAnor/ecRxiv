# Vegetation indicators for open lowland ecosystems

This folder (`NO_FUXX_00X`) contains the documentation for eight ecological condition indicators based on the functional composition of plant communities in Norwegian open lowland ecosystems, including naturally open and semi-natural systems.

## Indicators

Use the links below to open readable descriptions of the individual indicators, or look them up in the [![ecRxiv web app](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/_ecrxiv_logo_mono_svart_small.svg)](https://ecRxiv.com) web app.

| Indicator ID | Indicator name | Documentation |
| --- | --- | --- |
| **NO_FUBS_001** | Vegetation indicator for mowing and grazing | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUBS_001.html) |
| **NO_FUFO_001** | Vegetation indicator for phosphorus | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUFO_001.html) |
| **NO_FUJN_001** | Vegetation indicator for soil disturbance in natural systems | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUJN_001.html) |
| **NO_FUJS_001** | Vegetation indicator for soil disturbance in semi-natural systems | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUJS_001.html) |
| **NO_FULI_001** | Vegetation indicator for light | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FULI_001.html) |
| **NO_FUMO_001** | Vegetation indicator for moisture | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUMO_001.html) |
| **NO_FUNI_001** | Vegetation indicator for nitrogen | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUNI_001.html) |
| **NO_FUPH_001** | Vegetation indicator for pH | [![link](https://raw.githubusercontent.com/NINAnor/ecRxiv/main/docs/directLink2.svg)](https://raw.githack.com/NINAnor/ecRxiv/main/indicators/NO_FUXX_00X/R/NO_FUPH_001.html) |

## Shared workflow structure

Unlike most indicator folders in ecRxiv, which contain the documentation for a single indicator, this folder contains a collection of closely related indicator workflows. The indicators share much of the underlying data and data preparation code, including vegetation observations from the ANO, ASO and GRUK monitoring programmes, plant functional trait data, and reference communities derived from the generalized species lists underlying the Norwegian ecosystem classification system (NiN).

Keeping these workflows together avoids duplication of data and code, facilitates maintenance, and helps ensure consistency in the methods applied across the indicators. The selection of monitoring data, normalisation, statistical models and aggregation procedures may nevertheless differ between indicators.

Each QMD file in `R/` documents one indicator, and its rendered HTML file provides the corresponding readable documentation. The scripts in `R/helpers/` contain shared functions and routines for data cleaning, species name matching, bootstrapping reference communities, deriving scaling values and merging datasets. The `data/cache/` directory contains cached, processed datasets used by the indicator workflows. The `img/` and `results/` paths are used for optional figure and results exports.

## Citation and versioning

Although the indicators are stored in a common folder, each retains its own unique indicator ID, metadata, version number, publication log and recommended citation. Please use the recommended citation given in the documentation for the specific indicator you are using. `NO_FUXX_00X` is the name of the shared workflow folder, not an indicator ID.
