# results_to_mwr works

    Code
      suppressWarnings(suppressMessages(results_to_mwr(mwr_xls, "masswater",
        val_format)))
    Output
      # A tibble: 571 x 18
         `Monitoring Location ID` `Activity Type` `Activity Start Date`
         <chr>                    <chr>           <date>               
       1 ABT-026                  Field Msr/Obs   2022-05-15           
       2 ABT-077                  Field Msr/Obs   2022-05-15           
       3 ABT-301                  Field Msr/Obs   2022-05-15           
       4 ABT-312                  Field Msr/Obs   2022-05-15           
       5 DAN-013                  Field Msr/Obs   2022-05-15           
       6 ELZ-004                  Field Msr/Obs   2022-05-15           
       7 HOP-011                  Field Msr/Obs   2022-05-15           
       8 NSH-002                  Field Msr/Obs   2022-05-15           
       9 ABT-026                  Field Msr/Obs   2022-06-12           
      10 ABT-062                  Field Msr/Obs   2022-06-12           
      # i 561 more rows
      # i 15 more variables: `Activity Start Time` <chr>,
      #   `Activity Depth/Height Measure` <chr>, `Activity Depth/Height Unit` <chr>,
      #   `Activity Relative Depth Name` <chr>, `Characteristic Name` <chr>,
      #   `Result Value` <chr>, `Result Unit` <chr>, `Quantitation Limit` <chr>,
      #   `QC Reference Value` <chr>, `Result Measure Qualifier` <chr>,
      #   `Result Attribute` <chr>, `Sample Collection Method ID` <chr>, ...

# sites_to_mwr works

    Code
      suppressMessages(sites_to_mwr(mwr_xls, "masswater", val_format))
    Output
      # A tibble: 12 x 5
         `Monitoring Location ID` `Monitoring Location Name`    Monitoring Location ~1
         <chr>                    <chr>                         <chr>                 
       1 ABT-026                  Rte 2, Concord                42.465938             
       2 ABT-062                  Rte 62, Acton                 42.440765             
       3 ABT-077                  Rte 27/USGS, Maynard          42.432356             
       4 ABT-144                  Rte 62, Stow                  42.404519             
       5 ABT-162                  Cox Street bridge             42.399797             
       6 ABT-237                  Robin Hill Rd, Marlboro       42.346645             
       7 ABT-301                  Rte 9, Westboro               42.283169             
       8 ABT-312                  Mill Road, Westboro           42.269452             
       9 DAN-013                  Danforth Br, Hudson           42.40383              
      10 ELZ-004                  Elizabeth Br, Stow            42.426642             
      11 HOP-011                  Hop Br, Northboro             42.292157             
      12 NSH-002                  Nashoba, Commonwealth, W. Co~ 42.458966             
      # i abbreviated name: 1: `Monitoring Location Latitude`
      # i 2 more variables: `Monitoring Location Longitude` <chr>,
      #   `Location Group` <chr>

# upload_custom_dat works

    Code
      val_res$temp_dat
    Output
      # A tibble: 12 x 5
         `Monitoring Location ID` `Monitoring Location Name`    Monitoring Location ~1
         <chr>                    <chr>                         <chr>                 
       1 ABT-026                  Rte 2, Concord                42.465938             
       2 ABT-062                  Rte 62, Acton                 42.440765             
       3 ABT-077                  Rte 27/USGS, Maynard          42.432356             
       4 ABT-144                  Rte 62, Stow                  42.404519             
       5 ABT-162                  Cox Street bridge             42.399797             
       6 ABT-237                  Robin Hill Rd, Marlboro       42.346645             
       7 ABT-301                  Rte 9, Westboro               42.283169             
       8 ABT-312                  Mill Road, Westboro           42.269452             
       9 DAN-013                  Danforth Br, Hudson           42.40383              
      10 ELZ-004                  Elizabeth Br, Stow            42.426642             
      11 HOP-011                  Hop Br, Northboro             42.292157             
      12 NSH-002                  Nashoba, Commonwealth, W. Co~ 42.458966             
      # i abbreviated name: 1: `Monitoring Location Latitude`
      # i 2 more variables: `Monitoring Location Longitude` <chr>,
      #   `Location Group` <chr>

