# Broadside TS of gas-filled swimbladders at 500 m (Fig. 9).
using AcousticScattering

# Water properties in kg/m³ and m/s. Gas temperature is 10 °C.
depth_m = 500.0
density = 1026.0
sound_speed = 1490.0
pressure = 101325 + density * 9.80665 * depth_m
gas_density = pressure * 0.0289647 / (8.31446261815324 * 283.15)
gas_speed = sqrt(1.4 * pressure / gas_density)
gas = GasFilled(gas_density / density, gas_speed / sound_speed)

profiles = split.(readlines("data/scripts/figure_09_profiles.csv")[2:end], ',')
bands = split.(readlines("data/scripts/figure_09_bem_grid.csv")[2:end], ',')
results = ["species,asset,frequency_Hz,incidence_deg,depth_m,volume_mm3,length_mm,bem_panels,profile_bem_dB"]

for (species, low, high, panels, modes, tolerance) in bands
    # Convert the meridian from mm to m. All profiles have a volume of 4π/3 mm³.
    points = filter(row -> row[1] == species, profiles)
    asset = points[1][2]
    x = [parse(Float64, row[4]) * 1e-3 for row in points]
    r = [parse(Float64, row[5]) * 1e-3 for row in points]
    body = RevolvedBody(x, r)
    length_mm = 1000 * (first(x) - last(x))

    # Use the mesh resolution and mode limit selected for the frequency band.
    n = parse(Int, panels)
    m_max = parse(Int, modes)
    rtol = parse(Float64, tolerance)
    for frequency in parse(Int, low):100:parse(Int, high)
        k = 2pi * frequency / sound_speed
        solution = bem(body, gas, k; incidence_angle = pi / 2, n, m_max, rtol)
        ts = target_strength(solution)
        push!(results, join((species, asset, frequency, 90, depth_m, 4pi / 3, length_mm, n, ts), ','))
    end
end

write("data/scripts/figure_09_bem.csv", join(results, "\n"), "\n")
