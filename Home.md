> setkey(unit_dt, region)
> setkey(entry_dt_trait_0, region)
> missing_in_unit_dt <- unit_dt[!entry_dt_trait_0]
> print(unique(missing_in_unit_dt[, .(crop, region)]))
          crop region
 1:       Corn     AF
 2:   Soybeans     AF
 3:      Wheat     AF
 4: OSR-Canola     AF
 5:       Corn     AP
 6:   Soybeans     AP
 7:      Wheat     AP
 8: OSR-Canola     AP
 9:       Corn Africa
10:       Corn     EU
11:   Soybeans     EU
12:      Wheat     EU
13: OSR-Canola     EU
14:       Corn     LA
15:   Soybeans     LA
16:      Wheat     LA
17: OSR-Canola     LA
> missing_in_entry_dt_trait_0 <- entry_dt_trait_0[!unit_dt]
> print(unique(missing_in_entry_dt_trait_0[, .(crops, region)]))
Empty data.table (0 rows and 2 cols): crops,region