

### This script focuses on capital investment analysis


## Read in the data from irp report

irp_data_file <- "./data/input/sam/irp_investments.xlsx"


df_investment <- readxl::read_excel(irp_data_file,
                              sheet = 'SummaryInvest_with_IRPdata',
                              skip = 1,
                              col_names = TRUE) %>%
  dplyr::rename(inv_irp = IRP,
                inv_irp_like = IRP_like) %>% 
  dplyr::filter(Type == 'Absolute') %>% 
  dplyr::select(tech_code, inv_irp, inv_irp_like)


df_investment


##  Get Energy Investment Impact

est_multiplier_effects_model_investments <- function(InputData, InputAllList,
                                                    InputZMatList, InputRowVar,
                                                    ShockToIncluded, ShockValue,
                                                    InputDataInvt, 
                                                    InputOutputEffect,
                                                    InputGDPEffect,
                                                    InputIncomeEffect,
                                                    CommodityToIncluded){
  
  
  unconstr_inverse_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
  
  inverse_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)


  shock_mat <- create_shock_absolute_demand_mat(InputZMatList, InputRowVar,
                                                    ShockToIncluded,
                                                    ShockValue)
  
  data_val <- InputDataInvt
  
  
  mega_shock_mat <- shock_mat %>% 
    as.data.frame() %>% 
    tibble::rownames_to_column(var = "variables") %>% 
    dplyr::rename(shock_val = '.') %>% 
    dplyr::full_join(data_val %>% 
                       dplyr::rename(ref = inv_irp,
                                     irp_like = inv_irp_like),
                     by = c('variables' = 'tech_code')) %>% 
    replace(is.na(.), 0)
  
  lst_scen <- c('ref', 'irp_like')
  
  df_ref_data <- NULL
  df_other_data <- NULL
  
  for (scen in lst_scen){
    
    var_of_int <- c('variables', scen)
    
    shock_mat <- mega_shock_mat %>% 
      dplyr::select(all_of(var_of_int)) %>% 
      tibble::column_to_rownames(var = "variables") %>%
      as.matrix()
    
    
    unconstr_multiplier_mat <- unconstr_inverse_mat %*% shock_mat
    unconstr_multiplier_mat
    
    df_unconstr_multiplier_mat <- as.data.frame(unconstr_multiplier_mat) %>%
      tibble::rownames_to_column(var = "variables") %>%
      dplyr::as_tibble()
    
    df_effect_type <- df_unconstr_multiplier_mat %>%
      dplyr::mutate(multiplier_type = ifelse(variables %in% InputOutputEffect,
                                             "Output",
                                             ifelse(variables %in% InputGDPEffect,
                                                    "GDP",
                                                    ifelse(variables %in% InputIncomeEffect,
                                                           "Income", ifelse(variables %in% CommodityToIncluded,
                                                                            "total demand", NA))))) %>% 
        dplyr::filter(!is.na(multiplier_type)) %>%
        dplyr::group_by(multiplier_type) %>%
        dplyr::summarise(across(where(is.numeric), ~sum (.x, na.rm = TRUE)),
                         .groups = "drop") %>%
        dplyr::rename(variables = multiplier_type)
    
    df_combined <- dplyr::bind_rows(df_unconstr_multiplier_mat,
                                    df_effect_type)
    
    ifelse(scen == 'ref',
           df_ref_data <- dplyr::bind_rows(df_ref_data,
                                           df_combined),
           df_other_data <- dplyr::bind_rows(df_other_data,
                                             df_combined %>% 
                                               dplyr::rename(scen_value = scen) %>% 
                                               dplyr::mutate(scenario = scen))
           )
    
  }
  
  
  
  df_tot_combined <- df_ref_data %>% 
    dplyr::left_join(df_other_data,
                     by = c('variables'),
                     multiple = "all") %>% 
    dplyr::mutate(scen_diff = scen_value - ref,
                  scen_perc = scen_diff/ref)
  
}



df_investments_effects <- est_multiplier_effects_model_investments(df_sam, all_lst, zmat_lst,
                                                       row_var, '', 0,
                                                       df_investment, act_lst,
                                                       fac_lst, hhd_lst, com_lst)


df_investments_effects

# View(df_investments_effects)




#### ---- End of Script ---- ####



