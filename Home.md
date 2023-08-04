regional_hub	crop_material_stage	cms	crops	maturity	organization	season	country	planting_year	owners	state	county	field_name	homesite_name	questioncode	unit	product_name	brand_name	prod_type	product_rm	stack_abbreviation	stack_description	stage	stage_lev	region	region_lev	cnt_trait	multi_trait	v_trait
North America	Pre-Commercial 2.5	PreCommercial	Cotton	[100, 150]	Breeding	Spring	United States of America	2022	['JJBURG', 'KJOY', 'LLMAY', 'NNDIGH']	North Carolina	Halifax County	NCSC.31.22	Mount Olive, NC	LYLD_BE	Pounds/Acre	DP 2020 B3XF	DELTAPINE	Commercial	120	BG/BGII/COT102/DGT/RF	Bollgard 3 XtendFlex	PS2.5	8	NA	4	2	1914.8,1606.71	1760.76

entry_dt_trait[, multi_trait_avg := if (.N > 1) mean(as.numeric(value), na.rm = TRUE) else as.numeric(value), 
               by = .(regional_hub, crop_material_stage, cms, crops, maturity, organization, season, country, planting_year,
                      owners, state, county, field_name, homesite_name, questioncode, unit, product_name, brand_name,
                      prod_type, product_rm, stack_abbreviation, stack_description, stage, stage_lev, region, region_lev)]

Error in `[.data.table`(entry_dt_trait, , `:=`(multi_trait_avg, if (.N >  : 
  object 'value' not found

entry_dt_trait[, multi_trait_avg := if (.N == 1) as.numeric(multi_trait) else multi_trait_avg]
fwrite(entry_dt_trait, paste0(app_dir, '/', trait_file), sep = "\t")


entry_dt_trait[, multi_trait_avg := if (.N > 1) mean(as.numeric(multi_trait), na.rm = TRUE), 
               by = .(regional_hub, crop_material_stage, cms, crops, maturity, organization, season, country, planting_year,
                      owners, state, county, field_name, homesite_name, questioncode, unit, product_name, brand_name,
                      prod_type, product_rm, stack_abbreviation, stack_description, stage, stage_lev, region, region_lev)]


Error in eval(jsub, SDenv, parent.frame()) : 
  object 'multi_trait_avg' not found