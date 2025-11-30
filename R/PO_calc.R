# PQ Plot Calculation
library('tidyverse')


PQ_calc_func_SG4400UD_MV_US <- function(temp, pf, gridV_pu, dc_voltage, rated_power, ap_derate_pct) {
  
  rated_power <- rated_power * ap_derate_pct
  # Calculate the output after temp derating
  dpower <- if (temp > 50) {
    ((60-temp)*0.085+0.1)*rated_power 
  } else if (temp > 45) {
    ((50-temp)*0.01+0.95)*rated_power
  } else {
    rated_power
  }
  
  # Calculate the output after the DC voltage derating
  
  dpower_dc_voltage_derated <- if (temp > 45) {
    1300
  } else if (temp >18) {
    1500 - (temp - 18)/(27*200)
  } else {
    1500
  }
  
  dpower <- if(dc_voltage > dpower_dc_voltage_derated) {
    dpower - 0.00075 * (dc_voltage - dpower_dc_voltage_derated)*rated_power
  } else {
    dpower
  }
  
  dpower <- if(dpower < 0){
    0
  } else {
    dpower
  }
  
  # Calculate the output after the grid voltage derating
  dpower <- if(gridV_pu < 1) {
    dpower * as.numeric(gridV_pu)
  } else {
    dpower
  }
  
  
  # Calculate the output after the power factor correction
   dpower_pf <- dpower * sqrt(1 - 0.8^2)
  
  # Construct the table
  
  data <- data.frame(pos = seq(1, -1, -0.01)) %>%
    mutate(derated_power = dpower_pf,
           dpower = dpower,
           q = derated_power * pos, 
           p = ifelse(sqrt(dpower^2 - q^2) >= 0, sqrt(dpower^2 - q^2), NA))
  
  return(data)
}

PQ_calc_func_SG3150UD_MV_US <- function (temp, pf, gridV_pu, dc_voltage, rated_power, ap_derate_pct){
  
  rated_power <- rated_power * ap_derate_pct
  # Calculate the output after temp derating
  dpower <- if (temp > 45) {
    (60-temp)*0.095*rated_power 
  } else if (temp > 40) {
    ((45-temp)*0.01+0.95)*rated_power
  } else {
    rated_power
  }
  
  # Calculate the output after the DC voltage derating
  
  dpower_dc_voltage_derated <- if (temp > 40) {
    1300
  } else if (temp >18) {
    1500 - (temp - 18)/22*200
  } else {
    1500
  }
  
  dpower <- if(dc_voltage > dpower_dc_voltage_derated) {
    dpower - 0.00075 * (dc_voltage - dpower_dc_voltage_derated)*rated_power
  } else {
    dpower
  }
  
  dpower <- if(dpower < 0){
    0
  } else {
    dpower
  }
  
  # Calculate the output after the grid voltage derating
  dpower <- if(gridV_pu < 1) {
    dpower * gridV_pu
  } else {
    dpower
  }
  
  # Calculate the output after the power factor correction
  dpower_pf <- dpower * sqrt(1 - 0.8^2)
  
  # Construct the table
  
  data <- data.frame(pos = seq(1, -1, -0.01)) %>%
    mutate(derated_power = dpower_pf,
           dpower = dpower,
           q = derated_power * pos, 
           p = ifelse(sqrt(dpower^2 - q^2) >= 0, sqrt(dpower^2 - q^2), NA))
  
  return(data)
}


PQ_calc_func_SG3600UD_MV <- function (temp, pf, gridV_pu, dc_voltage, rated_power, ap_derate_pct){
  
  rated_power <- rated_power * ap_derate_pct
  # Calculate the output after temp derating
  dpower <- if (temp > 50) {
    (60-temp)*0.095*rated_power 
  } else if (temp > 45) {
    ((50-temp)*0.02+0.9)*rated_power
  } else {
    rated_power
  }
  
  # Calculate the output after the DC voltage derating
  
  dpower_dc_voltage_derated <- 1310
  
  dpower <- if(dc_voltage > 1360) {
    dpower - 0.1 * rated_power-(dc_voltage - 1360)/140*0.8*rated_power}
  else if(dc_voltage > 1310){
    dpower - ((dc_voltage-1310)/50*0.1)*rated_power
  } else {
    dpower
  }
  
  dpower <- if(dpower < 0){
    0
  } else {
    dpower
  }
  
  # Calculate the output after the grid voltage derating
  dpower <- if(gridV_pu < 1) {
    dpower * gridV_pu
  } else {
    dpower
  }
  
  # Calculate the output after the power factor correction
  dpower_pf <- dpower * sqrt(1 - 0.8^2)
  
  # Construct the table
  
  data <- data.frame(pos = seq(1, -1, -0.01)) %>%
    mutate(derated_power = dpower_pf,
           dpower = dpower,
           q = derated_power * pos, 
           p = ifelse(sqrt(dpower^2 - q^2) >= 0, sqrt(dpower^2 - q^2), NA))
  
  return(data)
}

PQ_calc_func_SG3425UD_MV <- function (temp, pf, gridV_pu, dc_voltage, rated_power, ap_derate_pct){
  
  rated_power <- rated_power * ap_derate_pct
  # Calculate the output after temp derating
  dpower <- if (temp > 50) {
    (60-temp)*0.09*rated_power 
  } else if (temp > 45) {
    ((50-temp)*0.02+0.9)*rated_power
  } else {
    rated_power
  }
  
  # Calculate the output after the DC voltage derating
  
  dpower_dc_voltage_derated <- 1310
  
  dpower <- if(dc_voltage > dpower_dc_voltage_derated) {
    dpower - ((dc_voltage - dpower_dc_voltage_derated)/190)*0.9*rated_power
  } else {
    dpower
  }
  
  #dpower <- if(dpower < 0){
  #  0
  #} else {
  #  dpower
  #}
  
  # Calculate the output after the grid voltage derating
  dpower <- if(gridV_pu < 1) {
    dpower * gridV_pu
  } else {
    dpower
  }
  
  # Calculate the output after the power factor correction
  dpower_pf <- dpower * sqrt(1 - 0.8^2)
  
  # Construct the table
  
  data <- data.frame(pos = seq(1, -1, -0.01)) %>%
    mutate(derated_power = dpower_pf,
           dpower = dpower,
           q = derated_power * pos, 
           p = ifelse(sqrt(dpower^2 - q^2) >= 0, sqrt(dpower^2 - q^2), NA))
  
  return(data)
}









