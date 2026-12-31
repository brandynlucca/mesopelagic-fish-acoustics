# Frequency and angle dependence of TS (Fig. 8).
library(acousticTS)

sizes <- read.csv("data/scripts/figure_08_length_distributions.csv")
bodies <- read.csv("data/scripts/figure_08_body_shapes.csv")
gas <- read.csv("data/scripts/figure_08_gas_geometry.csv")
lipid <- read.csv("data/scripts/figure_08_lipid_geometry.csv")

water_density <- 1026 # kg/m³
water_speed <- 1490 # m/s
frequencies <- c(seq(1000, 60000, 100), seq(60500, 250000, 500))
survey <- c(38000, 120000)
angles <- seq(-45, 45, 0.25)
grid <- rbind(data.frame(axis = "frequency", frequency_Hz = frequencies, angle_deg = 0),
              data.frame(axis = "angle", frequency_Hz = rep(survey, length(angles)),
                         angle_deg = rep(angles, each = 2)))

# The KRM uses sections in meters. Input dimensions are full axes in mm.
# Angles are relative to broadside, corresponding to pi/2 in acousticTS.
u <- seq(-pi / 2, pi / 2, length.out = 401)
amplitude <- function(length_mm, height_mm, width_mm, density, speed, medium_density, medium_speed) {
  shape <- arbitrary(x_body = length_mm * sin(u) / 2000, w_body = width_mm * cos(u) / 1000,
                     zU_body = height_mm * cos(u) / 2000, zL_body = -height_mm * cos(u) / 2000)
  response <- function(frequency, angle) {
    target <- fls_generate(shape = shape, g_body = density / medium_density,
                           h_body = speed / medium_speed, theta_body = pi / 2 + angle * pi / 180)
    fit <- target_strength(target, frequency = frequency, model = "KRM",
                           density_sw = medium_density, sound_speed_sw = medium_speed)
    extract(fit, "model")$KRM$f_bs
  }
  c(response(frequencies, 0), vapply(angles, function(x) response(survey, x), complex(2)))
}

# Average body cross sections in linear units over the length distribution.
body_power <- list()
for (sp in bodies$species) {
  body <- subset(bodies, species == sp)
  fish <- subset(sizes, species == sp)
  power <- numeric(nrow(grid))
  for (i in seq_len(nrow(fish))) {
    sl <- fish$length_mm[i]
    f <- amplitude(sl, sl * body$height_fraction, sl * body$width_fraction,
                   body$g * water_density, body$h * water_speed, water_density, water_speed)
    power <- power + fish$weight[i] * Mod(f)^2
  }
  body_power[[sp]] <- power
}

# Gas dimensions remain fixed at both depths. The resonance model in
# Scoulding et al. (2015, corrected 2022) returns power without phase.
# The tissue density is 1050 kg/m³, shear modulus 750 kPa and viscosity 3 Pa s.
frequency <- grid$frequency_Hz
k <- 2 * pi * frequency / water_speed
results <- list()
for (sp in unique(gas$species)) {
  bladder <- subset(gas, species == sp)
  for (depth in c(50, 500)) {
    pressure <- 101325 + water_density * 9.80665 * depth
    gas_density <- pressure * 0.0289647 / (8.31446261815324 * 283.15)
    power <- body_power[[sp]]
    for (i in seq_len(nrow(bladder))) {
      a <- bladder$sb_length_mm[i] / 2000
      b <- sqrt(bladder$sb_height_mm[i] * bladder$sb_width_mm[i]) / 2000
      r <- (a * b^2)^(1/3)
      e <- sqrt(1 - (b / a)^2)
      chi <- (a / b)^(2/3) * e / atanh(e)
      f0 <- sqrt(chi * (3 * 1.4 * pressure + 4 * 7.5e5) / water_density) / (2 * pi * r)
      radiation <- chi * water_density * k * r / 1050
      viscous <- 3 / (pi * 1050 * frequency * r^2)
      thermal_Q <- 2 * pi * frequency * r / (3 * (1.4 - 1)) *
        sqrt(gas_density * (240 * 4.184) / (pi * frequency * (5.5e-3 * 4.184))) /
        (1 + 200 / (2 * pi^2 * 1050 * frequency^2 * r^3))
      loss <- radiation + viscous + 1 / thermal_Q
      sigma <- (chi * r)^2 / ((1 - (f0 / frequency)^2)^2 + loss^2)
      phase <- k * a * sin(grid$angle_deg * pi / 180)
      directivity <- rep(1, length(phase)) # Broadside limit
      p <- phase[phase != 0]
      directivity[phase != 0] <- (sin(p) / p)^2
      power <- power + bladder$weight[i] * sigma * directivity
    }
    results[[paste(sp, depth)]] <- data.frame(grid, sigma_bs_m2 = power, species = sp,
                                              state = "Gas-filled swimbladder", depth_m = depth)
  }
}

for (sp in c("Cyclothone braueri", "Stomias boa", "Notoscopelus japonicus")) {
  results[[sp]] <- data.frame(grid, sigma_bs_m2 = body_power[[sp]], species = sp,
                              state = "Swimbladderless", depth_m = NA_real_)
}

# Add the body and lipid amplitudes before squaring to preserve phase.
# Wax ester density is 903 kg/m³ and sound speed is 1525 m/s.
for (sp in unique(lipid$species)) {
  fish <- subset(lipid, species == sp)
  power <- numeric(nrow(grid))
  for (i in seq_len(nrow(fish))) {
    x <- fish[i, ]
    flesh_speed <- x$h * water_speed
    body <- amplitude(x$length_mm, x$height_mm, x$width_mm, x$density, flesh_speed,
                      water_density, water_speed)
    wax <- amplitude(x$oil_length_mm, x$oil_height_mm, x$oil_width_mm, 903, 1525,
                     x$density, flesh_speed)
    power <- power + x$weight * Mod(body + wax)^2
  }
  results[[paste(sp, "lipid")]] <- data.frame(grid, sigma_bs_m2 = power, species = sp,
                                              state = "Lipid-filled swimbladder", depth_m = NA_real_)
}

predictions <- do.call(rbind, results)
predictions$TS_dB <- 10 * log10(predictions$sigma_bs_m2)
write.csv(predictions, "data/scripts/figure_08_acousticTS.csv", row.names = FALSE)
