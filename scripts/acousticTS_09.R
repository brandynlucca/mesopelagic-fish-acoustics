# Equal-volume reference models at broadside (Fig. 9).
library(acousticTS)

frequency <- seq(10000, 200000, 100) # Hz
depth <- 500 # m
water_density <- 1026 # kg/m³
water_speed <- 1490 # m/s
pressure <- 101325 + water_density * 9.80665 * depth
gas_density <- pressure * 0.0289647 / (8.31446261815324 * 283.15)
gas_speed <- sqrt(1.4 * pressure / gas_density)

# The four reconstructed cavities have the volume of a sphere of radius 1 mm.
# The equivalent prolate spheroids also retain the measured axial lengths.
radius <- 0.001
length_mm <- c("Argyropelecus aculeatus" = 2.471210584079407,
               "Melamphaes megalops" = 3.284627268857088,
               "Myctophum punctatum" = 3.9678908945053855,
               "Krefftichthys anderssoni" = 3.8470907306767876)

ball <- gas_generate(shape = sphere(radius_body = radius), theta_body = pi / 2,
                     density_fluid = gas_density, sound_speed_fluid = gas_speed)
ball <- target_strength(ball, frequency, model = "sphms", boundary = "gas_filled",
                        density_sw = water_density, sound_speed_sw = water_speed)
sphere_ts <- extract(ball, "model")$SPHMS$TS

results <- list()
for (sp in names(length_mm)) {
  a <- length_mm[[sp]] / 2000
  b <- sqrt(radius^3 / a)
  shape <- prolate_spheroid(semimajor_length = a, semiminor_length = b)
  target <- gas_generate(shape = shape, theta_body = pi / 2,
                         density_fluid = gas_density, sound_speed_fluid = gas_speed)
  fit <- target_strength(target, frequency, model = "psms", boundary = "gas_filled",
                         simplify_Amn = FALSE, density_sw = water_density, sound_speed_sw = water_speed)
  prolate_ts <- extract(fit, "model")$PSMS$TS

  # The resonance model in Scoulding et al. (2015, corrected 2022)
  # includes radiation, viscosity and thermal losses.
  e <- sqrt(1 - (b / a)^2)
  chi <- (a / b)^(2/3) * e / atanh(e)
  r <- (a * b^2)^(1/3)
  f0 <- sqrt(chi * (3 * 1.4 * pressure + 4 * 7.5e5) / water_density) / (2 * pi * r)
  radiation <- chi * water_density * (2 * pi * frequency / water_speed) * r / 1050
  viscous <- 3 / (pi * 1050 * frequency * r^2)
  thermal_Q <- 2 * pi * frequency * r / (3 * (1.4 - 1)) *
    sqrt(gas_density * (240 * 4.184) / (pi * frequency * (5.5e-3 * 4.184))) /
    (1 + 200 / (2 * pi^2 * 1050 * frequency^2 * r^3))
  loss <- radiation + viscous + 1 / thermal_Q
  sigma <- (chi * r)^2 / ((1 - (f0 / frequency)^2)^2 + loss^2)

  results[[sp]] <- data.frame(species = sp, frequency_Hz = frequency,
                              prolate_modal_dB = prolate_ts, sphere_modal_dB = sphere_ts,
                              scoulding_dB = 10 * log10(sigma))
}

write.csv(do.call(rbind, results), "data/scripts/figure_09_acousticTS.csv", row.names = FALSE)
