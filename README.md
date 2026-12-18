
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

## Raw discharge data

The raw discharge file is not included because it exceeds GitHub's file-size limit.

Download the continuous discharge data for USGS station 11379500, Elder Creek near Paskenta, California:

- [USGS monitoring station](https://waterdata.usgs.gov/monitoring-location/USGS-11379500)
- [USGS continuous discharge query](https://waterservices.usgs.gov/nwis/iv/?format=rdb&sites=11379500&startDT=2004-12-25&endDT=2004-12-30&parameterCd=00060&siteStatus=all)

The USGS parameter code 00060 represents discharge in cubic feet per second.

Save the downloaded data as:

```text
data/discharge_raw.csv
```
## Reaches data 
 The file `reaches_clean.rds` and `routing_reaches` are calulated with the watershed-project just use the `Elder Syntheic Streams Strahler use.shp` as the imput for reaches file section.  
 
 ## Citation

Kohnen, Samantha. *Elder Creek Storm Pulse Report*. Version 1.0.0, 2026.  
https://github.com/Sam-K-sdsu/elder-creek-storm-pulse
