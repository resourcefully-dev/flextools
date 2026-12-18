# Price of a kWh of heat in a window's objective

The highest marginal value a kW of electric load can take in the
window's objective, divided by the lowest positive COP (when below 1):
no kWh of compressor heat is worth more than it. For `"cost"` the
marginal value is the highest absolute import or (clipped) export price;
for `"grid"` the derivative of the squared net flow at its largest,
`2 * (max|L - G| + Pc + Pb)`; a weight `w` mixes both as the objective
does, a ramping penalty adds its largest derivative `4 * lambda * Pc`,
and the L1 ramp penalty its own, `2 * ramp`. A priced gas backup adds
its price times the highest COP (at least 1), the gas that a kW of
compressor load can save: the heat price then stays above the gas
whatever its price, and so do the slack and the comfort floor priced
from it.

## Usage

``` r
tank_heat_price(
  L,
  G,
  cop,
  Pc,
  Pb,
  objective,
  lambda,
  price,
  scale,
  ramp = 0,
  gas = 0
)
```

## Arguments

- L:

  numeric vector, static load (kW)

- G:

  numeric vector, production (kW)

- cop:

  numeric vector, coefficient of performance, or a matrix with one
  column per store

- Pc:

  numeric, compressor cap (kW), shared by the stores

- Pb:

  numeric, backup heater cap (kW); 0 means no backup heater

- objective:

  `"grid"`, `"cost"` or a number strictly between 0 and 1

- lambda:

  numeric, ramping penalty weight on the stores' summed compressor power

- price:

  numeric, highest absolute electricity price of the window

- scale:

  numeric, the weighted objective's price scale

- ramp:

  numeric, L1 ramp penalty on the stores' summed compressor power:
  `ramp * sum(|P_t - P_{t-1}|)` over the window, in the objective's
  price unit (EUR/kWh for `"cost"`), through one variable and two rows
  per slot, so a `"cost"` window without `lambda` stays an LP

- gas:

  numeric, the gas backup's price per kW of heat and slot in the
  objective, 0 where the gas is not priced

## Value

positive number, in the objective's units per kW of heat and slot
