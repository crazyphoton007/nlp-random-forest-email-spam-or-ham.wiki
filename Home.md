trait_dt[!crops %in% unique(entry_dt_trait_0$crops), .(crop, questioncode)]

unit_dt[!crops %in% unique(entry_dt_trait_0$crops), .(crop, region, uomcode)]
