

# The code is for general implementation of SAM multiplier models


## -- Different function -- ##



## This function focuses on getting the GDP estimates of the SAM by using two estimation approaches
est_gdp <- function(InputData, InputComList, InputActList, InputFactList,
                    InputInTaxList, InputHHList, InputGovList, 
                    InputSIList, InputRowList){
  
  gdp_fc_val <- InputData %>%
    dplyr::filter(variables  %in% InputFactList) %>%
    dplyr::select(all_of(InputActList)) %>%
    sum()
  
  ind_tax_val <- InputData %>%
    dplyr::filter(variables  %in% InputInTaxList) %>%
    dplyr::select(all_of(InputComList)) %>%
    sum()
  
  gdp_val1 = gdp_fc_val + ind_tax_val
  
  gdp_val1 <- dplyr::bind_cols(Variable = 'GDP',
                               approach = 'Factor Price',
                               Estimate = gdp_val1)
  
  
  hh_c_val <- InputData %>%
    dplyr::filter(variables  %in% c(InputComList, InputActList)) %>%
    dplyr::select(all_of(InputHHList)) %>%
    sum()
  
  gov_c_val <- InputData %>%
    dplyr::filter(variables  %in% c(InputComList)) %>%
    dplyr::select(all_of(InputGovList)) %>%
    sum()
  
  si_dstk_val <- InputData %>%
    dplyr::filter(variables  %in% c(InputComList)) %>%
    dplyr::select(all_of(InputSIList)) %>%
    sum()
  
  row_exp_val <- InputData %>%
    dplyr::filter(variables  %in% c(InputComList)) %>%
    dplyr::select(all_of(InputRowList)) %>%
    sum()
  
  
  row_imp_val <- InputData %>%
    dplyr::filter(variables  %in% InputRowList) %>%
    dplyr::select(all_of(InputComList)) %>%
    sum()
  
  gdp_val2 <- hh_c_val + gov_c_val + si_dstk_val + row_exp_val - row_imp_val
  gdp_val2
  
  
  gdp_val2 <- dplyr::bind_cols(Variable = 'GDP',
                               approach = 'Market Price',
                               Estimate = gdp_val2)
  
  df_gdp <- dplyr::bind_rows(gdp_val1, gdp_val2)
  
}


## This function focuses on extracting the disaggregated final demand of commodities and services
extract_fd_disag_mat <- function(InputData, InputComList, InputFDList){
  
  f_mat <- InputData %>% 
    dplyr::select(all_of(c(row_var, InputFDList))) %>%
    dplyr::filter(variables %in% c(InputComList)) %>%
    tibble::column_to_rownames(var = "variables") %>% 
    as.matrix()
  
}


## This function focuses on extracting the aggregated final demand of commodities and services
est_total_fd_mat <- function(InputData, InputComList, InputFDList){
  
  f_mat <- extract_fd_disag_mat(InputData, InputComList, InputFDList) %>%
    apply(MARGIN = 1,
          FUN = sum) %>% 
    as.matrix()
  
  colnames(f_mat) <- "final_dem"
  f_mat
  
}


## This function focuses on extracting the aggregated supply of commodities and services in an economy
extract_x_mat <- function(InputData, InputAllList, InputZMatList){
  
  x_mat <- InputData %>% 
    dplyr::select(all_of(InputAllList)) %>%
    dplyr::filter(variables %in% c(InputZMatList)) %>%
    tibble::column_to_rownames(var = "variables") %>% 
    apply(MARGIN = 1,
          FUN = sum) %>%
    as.matrix()

  colnames(x_mat) <- "tot_supply"
  x_mat
  
}


## This function focuses on extracting the B matrix of the economy
extract_B_mat <- function(InputData, InputAllList, InputZMatList){
  
  x_mat <- extract_x_mat(InputData, InputAllList, InputZMatList) %>% 
    as.numeric()
  
  Z_mat <- InputData %>%
    dplyr::select(all_of(InputZMatList)) %>%
    dplyr::filter(variables %in% c(InputZMatList)) %>%
    tibble::column_to_rownames(var = "variables") %>%
    as.matrix()
  
  mat_supply <- t(t(Z_mat) / x_mat)
  
}


## This function focuses on extracting the B-transpose matrix (for the push model) of the economy
extract_price_model_B_mat <- function(InputData, InputAllList, InputPMList){
  
  x_mat <- extract_x_mat(InputData, InputAllList, InputPMList) %>% 
    as.numeric()
  
  Z_mat <- InputData %>%
    dplyr::select(all_of(InputPMList)) %>%
    dplyr::filter(variables %in% c(InputPMList)) %>%
    tibble::column_to_rownames(var = "variables") %>%
    as.matrix()
  
  mat_supply <- t(t(t(Z_mat) / x_mat))
  
}


## This function focuses on estimating the I-B matrix of the economy
est_IB_mat <- function(InputData, InputAllList, InputZMatList, InputRowVar){
  
  B_mat = extract_B_mat(InputData, InputAllList, InputZMatList)
  
  var_lst <- setdiff(InputZMatList, InputRowVar)
  
  I_mat <- diag(length(var_lst))
  colnames(I_mat) <- var_lst
  rownames(I_mat) <- var_lst
  
  IB_mat <- I_mat - B_mat
  
}


## This function focuses on estimating the I-B transpose matrix (for the push model) of the economy
est_price_model_IB_mat <- function(InputData, InputAllList, InputPMList, InputRowVar){
  
  pm_B_mat = extract_price_model_B_mat(InputData, InputAllList, InputPMList)
  
  var_lst <- setdiff(InputPMList, InputRowVar)
  
  I_mat <- diag(length(var_lst))
  colnames(I_mat) <- var_lst
  rownames(I_mat) <- var_lst
  
  IB_mat <- I_mat - pm_B_mat
  
}


## This function focuses on estimating the inverse I-B matrix of the economy
est_invIB_mat <- function(InputData, InputAllList, InputZMatList, InputRowVar){
  
  IB_mat = est_IB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
  
  invIB_mat <- solve(IB_mat)
  
}


## This function focuses on estimating the inverse I-B matrix (for the push model) of the economy
est_price_model_invIB_mat <- function(InputData, InputAllList, InputPMList, InputRowVar){
  
  pm_IB_mat = est_price_model_IB_mat(InputData, InputAllList, InputPMList, InputRowVar)
  
  invIB_mat <- solve(pm_IB_mat)
  
}


## This function focuses on estimating  Supply Constrained Model inverse matrix of the economy
est_invM_N_mat <- function(InputData, InputAllList, InputZMatList, 
                           InputSupplyConst, ConstrVariable, InputRowVar){
  
  IB_mat = est_IB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
  
  var_lst <- setdiff(InputZMatList, InputRowVar)
  
  I_mat <- diag(length(var_lst))
  rownames(I_mat) <- var_lst
  colnames(I_mat) <- var_lst
  
  I_mat

  unconstr_mat <- -1 * diag(length(var_lst))
  rownames(unconstr_mat) <- var_lst
  colnames(unconstr_mat) <- var_lst
  
  unconstr_mat

  unconstr_var <- setdiff(var_lst, ConstrVariable)

  N_mat <- if(InputSupplyConst == "UnConstrained"){

    unconstr_mat
    
    Nmat <- unconstr_mat

    unconstr_IB_mat <- -1 * IB_mat

    Mmat <- unconstr_IB_mat

    invM_N_mat <- solve(Mmat) %*% Nmat

    } else if(InputSupplyConst == "Constrained"){

      other_Nmat <- unconstr_mat[, unconstr_var]
      constr_var_Nmat <- IB_mat[, ConstrVariable]
      constr_var_Nmat <- as.matrix(constr_var_Nmat)
      colnames(constr_var_Nmat) <- ConstrVariable

      unconstr_Nmat <- cbind(other_Nmat, constr_var_Nmat)
      Nmat = unconstr_Nmat[, var_lst]


      other_Mmat <- -1 * IB_mat[, unconstr_var]
      constr_var_Mmat <- I_mat[, ConstrVariable]
      constr_var_Mmat <- as.matrix(constr_var_Mmat)
      colnames(constr_var_Mmat) <- ConstrVariable

      unconstr_Mmat <- cbind(other_Mmat, constr_var_Mmat)
      Mmat = unconstr_Mmat[, var_lst]

      invM_N_mat <- solve(Mmat) %*% Nmat

      }
  
}


## This function focuses on comparing the normal SAM model and the Supply Constrained Model of the economy
est_change_impact_mat <- function(InputData, InputAllList, InputZMatList, 
                                  InputComList, InputFDList, InputExoList,
                                  InputSupplyConst, ConstrVariable, InputRowVar){
  
  invM_N_mat = est_invM_N_mat(InputData, InputAllList, InputZMatList, 
                              InputSupplyConst, ConstrVariable, InputRowVar)
  
  invIB_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
  
  
  var_lst <- setdiff(InputZMatList, InputRowVar)
  
  
  f_disag_mat = extract_fd_disag_mat(InputData, var_lst, InputExoList)
  
  
  
  f_change_mat <- matrix(0,
                         nrow = length(var_lst),
                         ncol = length(InputExoList))
  rownames(f_change_mat) <- var_lst
  colnames(f_change_mat) <- InputExoList
  f_change_mat

  f_change_mat['CHMF', 'ROW'] <- 0.1 

  f_change_mat
  
  print(f_disag_mat)
  print(f_change_mat)

  f_delta <- f_disag_mat * f_change_mat
  f_delta <- f_delta %>%
    apply(MARGIN = 1,
          FUN = sum)

  f_delta <- as.matrix(f_delta)
  colnames(f_delta) <- "fdelta"
  f_delta

  # 
  doutput_constr_vec <- invM_N_mat %*% f_delta 
  colnames(doutput_constr_vec) <- "output_constr"

  doutput_unconstr_vec <- invIB_mat %*% f_delta 
  colnames(doutput_unconstr_vec) <- "output_unconstr"

  df_constrcheck_mat <- cbind(fd_delta = f_delta,
                              output_constr_delta = doutput_constr_vec,
                              output_unconstr_delta = doutput_unconstr_vec)
  
}


###

est_multiplier_effects <- function(InputData, InputAllList,
                                   InputZMatList, InputRowVar, 
                                   ModelType, ConstrVariable, 
                                   CommodityToIncluded, InputOutputEffect,
                                   InputGDPEffect, InputIncomeEffect){
  
  multiplier_mat <- if(ModelType == 'UnConstrained'){
    
    invIB_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
    
  } else if(ModelType == 'Constrained'){
    
    df_invM_N_mat = est_invM_N_mat(InputData, InputAllList, InputZMatList, 
                                   ModelType, ConstrVariable,
                                   InputRowVar)
    
  } else {
    'Not sure what is going on.'
  }
  
  
  
}


est_multiplier_type_effects <- function(InputData,  InputAllList,
                                        InputZMatList, InputRowVar,
                                        ModelType, ConstrVariable,
                                        CommodityToIncluded, InputOutputEffect,
                                        InputGDPEffect, InputIncomeEffect){
  
  
  multiplier_mat <- est_multiplier_effects(InputData, InputAllList,
                                     InputZMatList, InputRowVar,
                                     ModelType, ConstrVariable,
                                     CommodityToIncluded, InputOutputEffect,
                                     InputGDPEffect, InputIncomeEffect)
    
    
  dataVal <- as.data.frame(multiplier_mat) %>%
    tibble::rownames_to_column(var = "variables") %>%
    dplyr::as_tibble() %>%
    dplyr::mutate(multiplier_type = ifelse(variables %in% InputOutputEffect,
                                           "Output",
                                           ifelse(variables %in% InputGDPEffect,
                                                  "GDP",
                                                  ifelse(variables %in% InputIncomeEffect,
                                                         "Income", ifelse(variables %in% CommodityToIncluded,
                                                                              "total demand", NA))))) %>%
    dplyr::filter(!is.na(multiplier_type)) %>%
    dplyr::select(all_of(c('multiplier_type', CommodityToIncluded))) %>%
    dplyr::group_by(multiplier_type) %>%
    dplyr::summarise(across(where(is.numeric), ~sum (.x, na.rm = TRUE)),
                     .groups = "drop")
  
  
}


## This function creates the shock model for relative increases such as percentages
create_shock_relative_demand_mat <- function(InputData, InputZMatList, 
                                             InputExoList, InputRowVar,
                                             CommodityToIncluded, ExoToIncluded,
                                             ShockValue){
  
  var_lst <- setdiff(InputZMatList, InputRowVar)
  
  df_shk <- dplyr::bind_cols(variables = CommodityToIncluded,
                             exo_var = ExoToIncluded,
                             shock = ShockValue)
  
  f_disag_mat = extract_fd_disag_mat(InputData, InputZMatList, InputExoList)

  fdemand_mat <- as.data.frame(f_disag_mat) %>%
    tibble::rownames_to_column(var = "variables") %>%
    tibble() %>%
    tidyr::pivot_longer(!variables,
                        names_to = 'exo_var',
                        values_to = "fd")

  df_fd_shock <- dplyr::full_join(fdemand_mat,
                                  df_shk,
                                  c('variables', 'exo_var')) %>%
    dplyr::mutate(shock = ifelse(is.na(shock), 0, shock),
                  fd_delta = fd * shock) %>%
        dplyr::group_by(variables ) %>%
        dplyr::summarise(fd_delta = sum(fd_delta, na.rm = TRUE),
                         .groups = "drop")

  shock_mat <- df_fd_shock %>%
    tibble::column_to_rownames(var = "variables") %>%
    as.matrix()

  shock_mat <- shock_mat[var_lst, ]
  
}


## This function creates the shock model for absolute increases such as percentages
create_shock_absolute_demand_mat <- function(InputZMatList, InputRowVar,
                                             CommodityToIncluded, ShockValue){
  
  var_lst <- setdiff(InputZMatList, InputRowVar)
  
  df_no_shk <- dplyr::bind_cols(variables = InputZMatList,
                                shock = 0) %>% 
    dplyr::filter(!variables %in% 
                    c(InputRowVar, CommodityToIncluded))
  
  df_shk <- dplyr::bind_cols(variables = CommodityToIncluded,
                             shock = ShockValue)
  
  
  shock_mat <- dplyr::bind_rows(df_no_shk, df_shk)
  
  shock_mat <- shock_mat %>%
    tibble::column_to_rownames(var = "variables") %>%
    as.matrix()

  shock_mat <- shock_mat[var_lst, ]
  
}


est_shk_multiplier_effects <- function(InputData, InputAllList,
                                       InputZMatList, InputExoList,
                                       InputRowVar, ModelType,
                                       ConstrVariable, ShockType,
                                       ShockToIncluded, ExoToIncluded,
                                       ShockValue, 
                                       CommodityToIncluded, InputOutputEffect,
                                       InputGDPEffect, InputIncomeEffect){
  
  inverse_mat <- if(ModelType == 'UnConstrained'){
    
    invIB_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
    
  } else if(ModelType == 'Constrained'){
    
    df_invM_N_mat = est_invM_N_mat(InputData, InputAllList, InputZMatList, 
                                   ModelType, ConstrVariable,
                                   InputRowVar)
    
  } else {
    'Not sure what is going on.'
  }
  
  shock_mat <- if(ShockType == 'Relative'){
    
    shock_rel_mat <- create_shock_relative_demand_mat(InputData, InputZMatList,
                                                      InputExoList, InputRowVar,
                                                      ShockToIncluded,
                                                      ExoToIncluded, ShockValue)
    
    } else if(ShockType == 'Absolute'){
    
    shock_abs_mat <- create_shock_absolute_demand_mat(InputZMatList, InputRowVar,
                                                      ShockToIncluded,
                                                      ShockValue)
    
    } else {
      
      'Not sure what is going on.'
      
      }
  
  multiplier_mat <- inverse_mat %*% shock_mat
  
  colnames(multiplier_mat) <- "tot_delta"
  
  multiplier_mat
  
  x_mat = extract_x_mat(InputData, InputAllList, InputZMatList)
  
  tot_impact_mat <- cbind(shock_mat, multiplier_mat, x_mat)
  
  df_tot_impact_mat <- as.data.frame(tot_impact_mat) %>%
    tibble::rownames_to_column(var = "variables") %>%
    dplyr::as_tibble() %>% 
    dplyr::mutate(shock_share = 100 * shock_mat/tot_supply,
                  delta_share = 100 * tot_delta/tot_supply)
  
  
  df_effect_type <- df_tot_impact_mat %>%
    dplyr::mutate(multiplier_type = ifelse(variables %in% InputOutputEffect,
                                           "Output",
                                           ifelse(variables %in% InputGDPEffect,
                                                  "GDP",
                                                  ifelse(variables %in% InputIncomeEffect,
                                                         "HHD Income", ifelse(variables %in% CommodityToIncluded,
                                                                              "total demand", NA))))) %>%
    dplyr::filter(!is.na(multiplier_type)) %>%
    dplyr::group_by(multiplier_type) %>%
    dplyr::summarise(across(where(is.numeric), ~sum (.x, na.rm = TRUE)),
                     .groups = "drop") %>% 
    dplyr::mutate(shock_share = 100 * shock_mat/tot_supply,
                  delta_share = 100 * tot_delta/tot_supply) %>% 
    dplyr::rename(variables = multiplier_type)
  
  
  df_total_mat <- dplyr::bind_rows(df_tot_impact_mat, 
                                   df_effect_type)
  
}


## Compared constrained and unconstrained models

est_multiplier_effects_model_comparions <- function(InputData, InputAllList,
                                                    InputZMatList, InputExoList,
                                                    InputRowVar, ModelType,
                                                    ConstrVariable, ShockType,
                                                    ShockToIncluded, 
                                                    ExoToIncluded,
                                                    ShockValue, 
                                                    CommodityToIncluded,
                                                    InputOutputEffect,
                                                    InputGDPEffect, 
                                                    InputIncomeEffect){
  
  
  unconstr_inverse_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
  
  inverse_mat <- if(ModelType == 'UnConstrained'){
    
    invIB_mat = est_invIB_mat(InputData, InputAllList, InputZMatList, InputRowVar)
    
  } else if(ModelType == 'Constrained'){
    
    df_invM_N_mat = est_invM_N_mat(InputData, InputAllList, InputZMatList, 
                                   ModelType, ConstrVariable,
                                   InputRowVar)
    
  } else {
    'Not sure what is going on.'
  }
  
  shock_mat <- if(ShockType == 'Relative'){

    shock_rel_mat <- create_shock_relative_demand_mat(InputData, InputZMatList,
                                                      InputExoList, InputRowVar,
                                                      ShockToIncluded,
                                                      ExoToIncluded, ShockValue)

  } else if(ShockType == 'Absolute'){

    shock_abs_mat <- create_shock_absolute_demand_mat(InputZMatList, InputRowVar,
                                                      ShockToIncluded,
                                                      ShockValue)

  } else {

    'Not sure what is going on.'

  }
  
  
  unconstr_multiplier_mat <- unconstr_inverse_mat %*% shock_mat
  colnames(unconstr_multiplier_mat) <- "unconstr_delta"
  unconstr_multiplier_mat
  
  multiplier_mat <- inverse_mat %*% shock_mat
  colnames(multiplier_mat) <- "model_delta"
  multiplier_mat
  
  tot_impact_mat <- cbind(shock_mat, multiplier_mat, unconstr_multiplier_mat)
  
  df_tot_impact_mat <- as.data.frame(tot_impact_mat) %>%
    tibble::rownames_to_column(var = "variables") %>%
    dplyr::as_tibble()
  
  df_effect_type <- df_tot_impact_mat %>%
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


  df_total_mat <- dplyr::bind_rows(df_tot_impact_mat,
                                   df_effect_type) %>% 
    dplyr::mutate(constrained = ifelse(variables %in% ConstrVariable,
                                       TRUE, FALSE),
                  delta_diff = (model_delta /unconstr_delta - 1),
                  delta_diff = ifelse(constrained == TRUE,
                                       NA, delta_diff)) %>% 
    dplyr::select(-constrained)
  
}


## -- End of Script -- ##

