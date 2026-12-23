# SFE6 · Chapter 33 · Barrier options

Wolfgang Karl Härdle, 23 December 2026. Python extension of SFEBarrier by Chinghsi Lee and Sai Niranjan Mohanamurali. The 2015 files retain their original parameters.

Run `python SFE6_Barrier.py` from this folder. Use NumPy 2.1.3, SciPy 1.16.3 and Matplotlib 3.10.6 for the reference rendering. The script reads barriertext.py, SFE6_QuantLet.png and DAX.csv, then writes transparent PDF and PNG overlays numbered by Keynote slide, including the caption and QuantLet logo. The top and bottom spaces accommodate editable Keynote text. Compare the PDFs against the figures directory.

## Data

DAX.csv contains 249 dates and index closes, without a header, from 2 January through 21 December 2026. [Archived Yahoo Finance DAX series](https://raw.githubusercontent.com/achl0902-web/back-testing/128d3f3fb9c08be57899967ac1489e1ecfaa5835/qld/data/macro/Y_GDAXI.csv). The example uses a hypothetical contract. A close at or below 22,500 knocks it out. March 20 and March 27 trigger it. Month-end monitoring plus expiry leaves a payoff of 1,286.97 index points before the premium.

## Valuation

Slides 16–23 use risk-neutral geometric Brownian motion. Spot and strike are 100, the barrier is 90 unless varied, volatility is 20%, the continuously compounded rate is 5%, maturity is one year and there are no dividends or rebates. The continuous value integrates a Brownian bridge survival weight over the terminal normal shock. The discrete estimates reuse 200,000 paths on nested grids, seed 3306. Continuous down-and-out 8.665472 plus down-and-in 1.785112 equals vanilla 10.450584. See [Broadie, Glasserman and Kou (1997)](https://doi.org/10.1111/1467-9965.00035) for the monitoring correction.
