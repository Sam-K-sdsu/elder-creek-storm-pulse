
# elder-creek-storm-pulse

# Storm Pulse Routing through a Synthetic Stream Network for Elder Creek Watershed, CA

This project visualizes a December 2004 storm pulse moving through a synthetic stream network in the Elder Creek watershed near Paskenta, California.

## Study area

- Watershed: Elder Creek
- USGS gage: 11379500
- Storm period: December 25–30, 2004
- Network reaches: 5,292
- Maximum cumulative travel time: 15 hours

## Main outputs

- Quarto summary report
- Synthetic stream-network metrics
- Effective-precipitation analysis
- Length-based pulse-routing analysis
- Synchronized three-panel animation

## Important limitation

The animation represents modeled pulse arrival through the synthetic network. It is not a hydraulic flood model and does not estimate flood depth, channel velocity, or inundation extent.
>>>>>>> 83b5abc (Add Elder Creek storm pulse project)
>>>>>>> 

## Raw discharge data

The file `data/discharge_raw.csv` is not included in this repository because it exceeds GitHub's 100 MB file limit it contains the full USGS period for elder creek for this project replace the file with `event.cssv` located in the data folder.

To reproduce the analysis:

1. Download the raw discharge data for Elder Creek near Paskenta, CA (USGS gage 11379500) for December 25–30, 2004.
2. Save the downloaded file as:

```text
data/discharge_raw.csv
```
## Reaches data 
 The file `reaches_clean.rds` and `routing_reaches` are calulated with the watershed-project just use the `Elder Syntheic Streams Strahler use.shp` as the imput for reaches file section.  
 
 ## Citation

Kohnen, Samantha. *Elder Creek Storm Pulse Report*. Version 1.0.0, 2026.  
https://github.com/Sam-K-sdsu/elder-creek-storm-pulse
