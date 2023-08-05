missing_in_trait_dt <- trait_dt[!interaction(trait_dt$crop, trait_dt$questioncode) %in% interaction(entry_dt_trait_0$crops, entry_dt_trait_0$questioncode), ]
unique(missing_in_trait_dt[c("crop", "questioncode")])



missing_in_trait_dt <- trait_dt[!interaction(trait_dt$crop, trait_dt$questioncode) %in% interaction(entry_dt_trait_0$crops, entry_dt_trait_0$questioncode), ] > unique(missing_in_trait_dt[c("crop", "questioncode")]) Error in `[.data.table`(missing_in_trait_dt, c("crop", "questioncode")) :    When i is a data.table (or character vector), the columns to join by must be specified using 'on=' argument (see ?data.table), by keying x (i.e. sorted, and, marked as sorted, see ?setkey), or by sharing column names between x and i (i.e., a natural join). Keyed joins might have further speed benefits on very large data due to x being sorted in RAM.


<!--EndFragment-->
</body>
</html>


missing_in_unit_dt <- unit_dt[!interaction(unit_dt$crop, unit_dt$region, unit_dt$uomcode) %in% interaction(entry_dt_trait_0$crops, entry_dt_trait_0$region, entry_dt_trait_0$uomcode), ]
unique(missing_in_unit_dt[c("crop", "region", "uomcode")])
