with tt1 as (
select distinct 
cr.capacity_request_id
,cr.crops
,cr.regional_hub
,cr.maturity
--,cr.region
,cr.organization
,cr.season
  ,cr.owners
--  ,cr.requester
----,eelp.setid as eelp_setid
----,eelp.set_name as eelp_set_name
,sg.l0_name as country
,cr.market
,cr.sub_market 
,cr.protocolid 
,ese.experiment_id 
,ese.experiment_name 
----,ese.access_usergroups
,cr.planting_year
,ese.setid
,ese.set_name
,cr.crop_material_stage
----,TRANSLATE(UPPER(crop_material_stage),'- .0123456789','')  as cms
,TRANSLATE(crop_material_stage,'- .0123456789','')  as cms
--,cr.total_plots
--,cr.plots_per_site
,ese.entryid
--,ese.sets_material_id
,ese.origin
,ese.pedigree
,ese.iscontrol
,ese.rep
,sg.l1_name as state
,sg.l2_name as county
,sg.sub_site_id
,sg.field_name
,sg.homesite_name
,sg.plot_id
,sg.planting_session_code
----,ese.access_growergroups
,ese.deactivationreason as ese_deactivationreason
,ese.deactivationreason_coded as ese_deactivationreason_coded
,case when ese.deactivationreason is null then 'False'
      when ese.deactivationreason='' then 'False'
      else 'True' end as ese_isdeactivated
--,sg.ranges
--,sg.columns
----,f.breeding_location.reference_id br_loc_ref_id
----,f.grower_name
----  ,gbc.grower_program
from
bcs-breeding-datasets.velocity.capacity_request cr 
inner join bcs-breeding-datasets.velocity.experiment_sets_entries ese 
        on cr.capacity_request_id = ese.capacity_request_id and cr.protocolid=ese.protocolid
inner join bcs-breeding-datasets.velocity.sets_geography sg 
        on ese.setid = sg.setid and ese.entryid = sg.entryid
----left outer join product360-datasets.performance.FieldsV1 f
----        on (sg.field_name=f.name)
------  gbc.grower_program is null mostly for cotton
----  left outer join location360-datasets.environmental_data_cube.global_banding_criteria gbc
----         on (    cr.planting_year=gbc.planting_year
----             and sg.field_name=gbc.field_name)
where cr.organization = 'Breeding' ----'Market Development', 'Production Research', 'Breeding'
and cr.crops in ( ?crop ) 
and sg.l0_name in ( ?country ) 
and cr.planting_year > ?planting_year 
--
--and cr.crops in ( 'Cotton' ) 
--and sg.l0_name in ( 'United States of America','Canada' ) 
--and cr.planting_year = 2021 
----and cr.crop_material_stage in ('Commercial')
--
),
ea as (
    select * from bcs-breeding-datasets.velocity.entry_answers where  
    questioncode in (?questioncode)
    --questioncode in ('ACHDT','MST_BE','MST_SA','PLTDT','TWT','TWT_BE','TWT_SA','TGWT','TGWT_SA','TGWT_BE','GYLD_BE','GYLD_SA','LP','SDCYLD_SA','LYLD_SA','SDCYLD_BE','LYLD_BE')
    ),
prod as (SELECT distinct
   --products.geoadmL0,
   products.type, 
   --products.name as product_name,
   products.display_name as product_name,
   products.brand.name as brand_name,
   products.brand.brand_family,
   --products.brand.brand_family_code,
   products.brand.is_competitor,
   products.location.l0_name,
   ----rm.value as cm_rm,
   products.relative_maturity as product_rm,
   products.manufacturing_name,
   products.legacy_attributes.lexicon_crop_name,
   products.legacy_attributes.lexicon_stage,
   products.product_trait_stack.marketing_name,
   products.product_trait_stack.stack_abbreviation,
   products.product_trait_stack.stack_description,
   products.product_trait_stack.is_active as trait_stack_is_active,
   --cp.germplasm.midas_germplasm_id,
   germplasms.legacy_attributes.pedigree--,
   --an.value as crop
from `product360-datasets.products.ProductsV2` as products
----join unnest(products.relative_maturity_groups) rm 
left join
(select * from  `product360-datasets.pipeline.GermplasmV1` as g
       left join unnest(g.product_synonym_group_ids) as product_synonym_group_id) as germplasms 
on products.product_synonym_group.product_synonym_group_id = germplasms.product_synonym_group_id
where 1=1 
and products.deleted.time is NULL
----and products.location.l0_name in (?country) # this may causing missing product name in join
and products.legacy_attributes.lexicon_crop_name in (?crop_upper)
----and products.location.l0_name in ('United States of America','Canada') -- could use country directly
----and products.legacy_attributes.lexicon_crop_name='COTTON'
----
    )
select distinct tt1.*
,ea.questioncode
,ea.answermethod
,ea.attribute
--,ea.localizedvalue
,ea.value
,ea.uomcode
--,ea.valuetype
,ea.isdeactivated as ea_isdeactivated
,ea.isdeactivated_dsr
,ea.isdeactivated_qaqc
,ea.reason_dsr
,ea.reason_qaqc
----   ,prod.geoadmL0
   ,prod.type as prod_type
   ,prod.product_name
   ----,prod.manufacturing_name
   ----,prod.is_competitor
   ,prod.brand_name
   ,prod.brand_family
   ,prod.product_rm
   ,prod.marketing_name
   ,prod.stack_abbreviation
   ,prod.stack_description
from tt1
left outer join ea on tt1.entryid = ea.entryid
left outer join prod on (tt1.country = prod.l0_name
              and tt1.pedigree=prod.pedigree
              and lower(tt1.crops) = lower(prod.lexicon_crop_name)
              ----and tt1.cms=prod.type
              )
where 1=1
----and (ea.isdeactivated is null or ea.isdeactivated='False')
----and ese.deactivationreason is null
