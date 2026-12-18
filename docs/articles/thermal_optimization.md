# Thermal optimization

Function
[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
optimizes a **heat pump that charges one thermal tank** (e.g. a domestic
hot water or a buffer tank), which the heat demand of the building
discharges. It solves one independent optimization problem per
**optimization window** (typically one day), with the same objectives,
optimization windows and solvers as
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md):

- Minimize the power exchanged with the grid (net power), with
  `opt_objective = "grid"` (QP, [OSQP](https://osqp.org/))
- Minimize the energy cost, with `opt_objective = "cost"` (LP,
  [HiGHS](https://highs.dev/), or QP when `lambda > 0`)
- Minimize a weighted combination of net power and cost, with a numeric
  `opt_objective` between `0` and `1` (QP)

The tank plays the role of the battery: it stores heat, so the
compressor can run when electricity is cheap or locally produced, and
the tank delivers the heat later. On top of the compressor, the heat
pump can have a **resistive backup heater** (or, for a hybrid heat pump,
a **gas backup**), and the comfort floor of the tank is **soft**: when
neither the compressor nor the backup heater can keep the tank above it,
the tank keeps giving heat below its comfort temperature, down to the
temperature of the inlet water, and the optimization reports the heat
demand served that way, or not at all, as **unmet heat** instead of
failing. The gas of a hybrid heat pump can be priced with `gas_price`:
under the cost objective, the solver then chooses between the gas boiler
and the compressor on price, hour by hour, instead of keeping the boiler
as a last resort. In this article, we’ll cover the tank model, the
backup heater, the gas backup (priced or not) and the soft comfort
floor, followed by worked examples.

## Tank model

The decision variables of every optimization window, with $`T`$ time
slots of $`\Delta t`$ hours, are:

- $`P_t`$ : Electric power of the compressor (kW)
- $`B_t`$ : Power of the backup heater (kW). It is resistive, so its
  electric power is also its heat ($`COP = 1`$). Only a variable when
  the heat pump has a backup heater (`Pb > 0`)
- $`H_t`$ : Heat of the gas backup (kW thermal), such as the boiler of a
  hybrid heat pump. Only a variable when the heat pump has one
  (`Pg > 0`); see [Gas backup](#gas-backup)
- $`S_t`$ : Level of the tank at the end of slot $`t`$ (kWh thermal):
  the heat it holds above the **inlet temperature**, the temperature of
  the cold water that refills it. At $`S_t = 0`$ the tank is at the
  inlet temperature and gives no more heat

And the parameters:

- $`Q_t`$ : Heat demand (kW thermal), the column `heat_demand` of
  `opt_data`
- $`COP_t`$ : Coefficient of performance of the compressor, the column
  `cop` of `opt_data`. $`COP_t = 0`$ means the compressor cannot serve
  the tank in that slot (e.g. while it defrosts or serves another
  circuit)
- $`T_{cap}`$ : Tank capacity (kWh thermal), `Tcap`: the heat between
  the inlet temperature and the top of the tank
- $`P_c`$ : Maximum electric power of the compressor, `Pc`
- $`P_b`$ : Rating of the backup heater, `Pb` (`NULL` or `0` without
  one)
- $`P_g`$ : Rating of the gas backup (kW thermal), `Pg` (`NULL` or `0`
  without one). A tank has one backup at most: `Pb` and `Pg` cannot both
  be above 0
- $`SOC_{min}`$ : Comfort floor of the tank (%), the lowest level that
  still delivers heat at the comfort temperature
- $`SOC_{max}`$ : Top of the tank (%)
- $`l`$ : Standing loss of the tank (% per hour), `loss`
- $`S_0`$ : Level before the first slot of the window

The level of the tank follows the heat balance:

``` math
S_t = S_{t-1} \left(1 - \frac{l}{100}\right)^{\Delta t} + \left(COP_t \cdot P_t + B_t + H_t - Q_t\right) \Delta t \quad t \in T
```

with the following constraints:

- The level stays between the comfort floor and the top of the tank. The
  floor is soft (see [Soft comfort floor](#soft-comfort-floor)): the
  level can go below it, down to the inlet temperature ($`S_t = 0`$) at
  most:

``` math
T_{cap} \frac{SOC_{min}}{100} \le S_t \le T_{cap} \frac{SOC_{max}}{100} \quad t \in T
```

- The compressor runs between 0 and its maximum power, and not at all
  where the COP is 0:

``` math
0 \le P_t \le P_c, \qquad P_t = 0 \;\; \text{where} \;\; COP_t = 0 \quad t \in T
```

- The backup heater runs between 0 and its rating, **also where the COP
  is 0**:

``` math
0 \le B_t \le P_b \quad t \in T
```

- So does the gas backup:

``` math
0 \le H_t \le P_g \quad t \in T
```

- Every window ends at least as full as the reference level
  $`S_{ref} = T_{cap} \cdot SOC_{ini} / 100`$ (or as full as the top of
  the tank allows), so that a window does not empty the tank at the
  expense of the next one, and one that started lower fills it back:

``` math
S_T \ge S_{ref}
```

Where a window cannot meet a grid capacity, it may end below $`S_{ref}`$
at a price above the heat of the compressor and below the capacity’s:
the grid capacity outranks the return to the reference level, which
outranks the energy price.

- The heat pump’s electric load $`P_t + B_t`$ is part of the net power
  of the site, $`L_t + P_t + B_t - G_t`$, which must stay within the
  grid import and export capacities, as in the [net power
  article](https://resourcefully-dev.github.io/flextools/articles/minimize_net_power.html),
  unless they cannot be met (see [Soft grid
  capacities](#soft-grid-capacities)).

### Litres and temperatures

The model counts the heat in the tank in kWh, but a tank is usually
described by its **volume** and its **temperatures**. Assuming a mixed
tank (one temperature for all its water), the heat it holds above the
inlet temperature $`T_{in}`$ is:

``` math
S = V \cdot c_p \cdot \left(T - T_{in}\right), \qquad c_p = \frac{4.186}{3600} \approx 0.001163 \; \text{kWh / (L K)}
```

So a tank of volume $`V`$ (L) that can be heated up to $`T_{max}`$, with
a comfort floor at $`T_{floor}`$, translates into the arguments of
[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
as:

``` math
T_{cap} = V \cdot c_p \cdot \left(T_{max} - T_{in}\right), \qquad
SOC_{min} = 100 \cdot \frac{T_{floor} - T_{in}}{T_{max} - T_{in}}, \qquad
SOC_{max} = 100
```

and the level $`S_t`$ back into the temperature
$`T_t = T_{in} + S_t / (V c_p)`$. For example, 300 L between an inlet
temperature of 20 °C and a maximum of 55 °C hold
$`300 \cdot 0.001163 \cdot 35 \approx 12.2`$ kWh, and a comfort floor at
30 °C is $`SOC_{min} \approx 28.6\%`$.

### Optimization windows

The level carries from one window to the next, so the windows are solved
in order. They are the windows of the other optimization functions, one
every `window_days` days from `window_start_hour`, plus the **partial
windows** that the run cuts at both ends:

- When the first time slot of the run is not a window start (e.g. a run
  from 00:00 with `window_start_hour = 6`), the slots up to the first
  window start form a **leading window**. It starts from `SOCini`, and
  it must also end at least as full as the reference level.
- The slots after the last full window form a **trailing window**.

Both are optimized like any other window. Only the first
`flex_window_hours` of every window are optimized, and the slots after
them run the static schedule of the heat pump, the column `flexible` of
`opt_data`. So with `flex_window_hours = 24` (and `window_days = 1`)
**every time slot is optimized**.

The slots that run `flexible` behave like the tank too: at the top, the
compressor stops as a thermostat would (its power is the static schedule
reduced to what keeps the tank at $`SOC_{max}`$), and below the comfort
floor the tank cools down to the inlet temperature at most, with unmet
heat as in the optimized slots.

## Objective

The objective is the one of the battery, with the heat pump’s electric
load $`P_t + B_t`$ in place of the battery’s power, plus a linear term
on the heat of each backup. The gas backup’s heat $`H_t`$ is not
electric load (see [Gas backup](#gas-backup)): it is only in its linear
term, never in the net power. For the net power objective:

``` math
\min_{P_t,\, B_t,\, H_t} \; \sum_{t=1}^{T} \left(L_t + P_t + B_t - G_t\right)^2 + \lambda \sum_{t=1}^{T-1}\left(P_{t+1} - P_t\right)^{2} + \sum_{t=1}^{T} 2h \cdot \left(B_t + H_t\right)
```

and for the energy cost objective, with the imported power $`I_t`$ and
exported power $`E_t`$ of the [cost
article](https://resourcefully-dev.github.io/flextools/articles/minimize_cost.html)
and $`I_t - E_t = L_t + P_t + B_t - G_t`$:

``` math
\min_{P_t,\, B_t,\, H_t,\, I_t,\, E_t} \; \sum_{t=1}^{T} \Big( I_t \cdot PI_t - E_t \cdot PE_t \Big) + \lambda \sum_{t=1}^{T-1}\left(P_{t+1} - P_t\right)^{2} + \sum_{t=1}^{T} 2h \cdot B_t + \sum_{t=1}^{T} c^H \cdot H_t,
\qquad
c^H = \begin{cases} 2h & \text{unpriced gas} \\ \pi^H & \text{priced gas} \end{cases}
```

with $`\pi^H`$ = `gas_price`, the price of a kWh of the gas backup’s
heat (see [Priced gas](#priced-gas)). A tank has one backup at most, so
$`B_t`$ or $`H_t`$ (or neither) is in the problem, never both.

The weighted objective combines both as described in the [combined
optimization
article](https://resourcefully-dev.github.io/flextools/articles/combined_optimization.html),
with the same linear terms, except a priced gas backup’s: its gas joins
the cost part like the import price, at $`c^H = (1 - w)\,\pi^H`$ for a
weight `w` below 1. Under `"grid"` the gas cannot be priced (`gas_price`
stops with an error), so the gas backup always pays $`2h`$ there. When
the comfort floor or the grid capacities cannot be held, the window gets
the further terms described below.

### Smoothing the compressor

With hourly prices and 15-minute slots, every slot of an hour costs the
same. The cost objective with `lambda = 0` is an LP, and the heat an
hour needs can then be split in many ways at the same cost: four slots
at a quarter of the power, or one at full power and three off. HiGHS
returns a vertex of the problem, which is one of the uneven splits, so
the compressor runs at full power for part of the hour and is off for
the rest, and from one hour to the next it may alternate between the
two.

`ramp` adds an L1 penalty on the changes of the compressor’s power (with
several stores, of $`\sum_s P_{s,t}`$):

``` math
\ldots + \rho_r \sum_{t=2}^{T} \lvert P_t - P_{t-1} \rvert
\quad\text{as}\quad
\ldots + \rho_r \sum_{t=2}^{T} d_t, \qquad d_t \ge P_t - P_{t-1}, \quad d_t \ge P_{t-1} - P_t
```

with $`\rho_r`$ = `ramp` in EUR/kWh, on the same footing as the prices:
a change of 1 kW between two slots costs as much as importing 1 kW for
one slot at `ramp` EUR/kWh. Among schedules of the same cost, it picks
the one that changes power the least, which within an hour of one price
is one power for the whole hour. It stays linear, so the problem stays
an LP on HiGHS, with one variable and two rows more per slot.

How large: on a year of a 3 kW heat pump with a 10 kWh tank, losing 1 %
per hour, at 15 minutes under hourly prices, `ramp = 0.002` took the
hours whose four slots are not at one power from 33 % to 11 %, removed
every reversal between full power and off, and raised the electricity
cost by 0.06 % and the heat made by 0.05 %, for 1.3 times the LP’s solve
time. `0.001` is too weak with a tank that loses more (2 % per hour),
and higher values start to give up real price differences for
smoothness. The same percentages held for 6 and 12 kW heat pumps with
their tanks scaled along.

`lambda` smooths too, quadratically, but it turns the problem into a QP
for OSQP: in the same comparison it took 3.8 times the LP’s solve time,
and OSQP’s accuracy, after rounding, left a few Wh of heat unmet in some
windows that have a schedule. The L1 penalty has a tie of its own:
within an hour between two different levels, every monotone path has the
same total change, so a single full step may still fall mid-hour. That
is one step, never an alternation. `ramp` is read for
`opt_objective = "cost"` only, where it is a price; with `lambda > 0`
both apply, on OSQP. The default, 0, is the LP without it.

### Compressor first, backup heater second, comfort last

The linear terms order the ways to cover the heat demand. They are built
from the **heat price** $`h`$ of the window: the highest value that one
kW of electric load can take in the window’s objective, divided by the
lowest positive COP when it is below 1, so that no kWh of heat from the
compressor is worth more than $`h`$:

| Objective | Heat price $`h`$ |
|----|----|
| `"cost"` | $`\max_t \left(\lvert PI_t \rvert, \lvert PE_t \rvert\right)`$, the highest electricity price of the window |
| `"grid"` | $`2 \left(\max_t \lvert L_t - G_t \rvert + P_c + P_b\right)`$, the largest derivative of the squared net power |
| weight `w` | `w` times the grid value (scaled as the net power term) plus `1 - w` times the cost value |

and with `lambda > 0` the largest derivative of the ramping penalty,
$`4 \lambda P_c`$, is added to it, and with `ramp > 0` that of the L1
penalty, $`2 \rho_r`$. With a priced gas backup (`gas_price`, see [Gas
backup](#gas-backup)), its price in the objective times the highest COP
of the window (at least 1) is added too: the gas that one kW of
compressor load can save. Then:

- **The backup heater** pays $`2h`$ per kW of heat on top of its
  electricity, which the objective already sees like the compressor’s.
  Its heat is therefore always more expensive than the compressor’s, so
  it only runs for the heat the compressor cannot deliver, either
  because the compressor is at $`P_c`$, or because its COP is 0. It
  never runs to absorb a PV surplus or a cheap hour that the compressor
  could absorb.
- **The gas backup** pays the same $`2h`$ per kW of heat, at the same
  rank, unless its gas is priced with `gas_price` (see [Gas
  backup](#gas-backup)).
- **Missing a grid capacity** costs $`10h`$ per kW (see [Soft grid
  capacities](#soft-grid-capacities)).
- **Going below the comfort floor** costs $`20h / \Delta t`$ per kWh
  below it and time slot, more than any kWh of heat the compressor, the
  backup heater or a missed grid capacity can deliver. So the tank only
  cools below its floor when they cannot hold it, and is brought back
  above it as soon as they can.

### Gas backup

The gas backup, `Pg`, adds heat to the tank like the backup heater, but
its heat is not electricity: gas does not flow through the grid
connection. $`H_t`$ is therefore only in the heat balance of the tank.
It is not part of the net power $`L_t + P_t + B_t - G_t`$ that every
objective is evaluated on, nor of the grid capacities and their slack,
and the heat price $`h`$ does not count it. The heat pump’s electric
load stays $`P_t + B_t`$ (with $`B_t = 0`$, since a tank has one backup
at most).

It pays $`2h`$ per kW of heat, the backup heater’s price without its
electricity. So it ranks like the backup heater: it only runs for the
heat the compressor cannot deliver (at $`P_c`$, at a COP of 0, or held
back by an import capacity), before a grid capacity is missed and before
the tank cools below its floor, and never to absorb a PV surplus or a
cheap hour. The gas itself is not priced: its cost is not weighed
against electricity, and is left to the report of the results. An import
capacity that holds back the compressor and the backup heater does not
hold back the gas backup.

#### Priced gas

`gas_price` prices the gas backup’s heat instead, as $`\pi^H`$ in EUR
per kWh of heat: the price of the gas the boiler burns for it, its
efficiency and taxes included, on the same footing as `price_imported`.
Under `"cost"` the gas backup’s term becomes

``` math
\ldots + \pi^H \sum_{t=1}^{T} H_t
```

so the solver weighs each kWh of gas heat against the compressor’s at
$`PI_t / COP_t`$, slot by slot and across the storage of the tank: the
boiler runs in the hours where its heat is the cheaper, also where the
compressor has room, and the tank is heated ahead on cheap electricity
where that costs less than gas later. Under a weight `w` below 1, the
gas joins the cost part of the objective as the import price does, at
$`(1 - w)\,\pi^H`$; the grid part still does not see it.

The heat price $`h`$ adds $`\pi^H`$ (times $`1 - w`$ under a weight)
times the highest COP of the window, so that missing a grid capacity,
which can only buy compressor heat, and going below the comfort floor
stay dearer than the gas whatever its price: a priced gas backup still
runs, as far as it can, before either. `gas_price` needs `Pg > 0`. Under
`"grid"` it stops with an error, as `ramp` does, and a weight of 1 runs
without it; `NULL`, the default, is the unpriced gas backup above.

### House behind the tank

A space-heating tank can carry the building it heats as a second store,
`Hcap` and `Hloss` (both or neither): a “virtual RC battery”. Heat the
interior above its setpoint and it gets warmer, and that heat slowly
leaks away. Two decision variables join the problem:

- $`F_t \ge 0`$ : Heat the tank passes to the house (kW thermal). It has
  no cap of its own
- $`R_t`$ : Level of the house at the end of slot $`t`$ (kWh thermal),
  the heat its interior holds above its setpoint: 0 at the setpoint,
  $`H_{cap}`$ at the top of its comfort band

and the heat demand $`Q_t`$ becomes the house’s. With $`l_h`$ the loss
of the house (% per hour), `Hloss`:

``` math
S_t = S_{t-1} \left(1 - \frac{l}{100}\right)^{\Delta t} + \left(COP_t \cdot P_t + B_t + H_t - F_t\right) \Delta t, \qquad
R_t = R_{t-1} \left(1 - \frac{l_h}{100}\right)^{\Delta t} + \left(F_t - Q_t\right) \Delta t
```

``` math
0 \le R_t \le H_{cap}, \qquad S_T + R_T \ge S_0 + R_0
```

The floor of the house at its setpoint is hard: the demand is always
served from the house, or through it from the tank, and the heat the
tank cannot give is unmet heat as without a house. The end condition is
on the heat in both stores, soft as the tank’s. Everything else (the
band of the tank, its soft floor, the backups and their order) is
unchanged. The house starts the run at its setpoint, and its level
carries from one window to the next like the tank’s.

Nothing orders the two stores: the losses do. The schedule holds heat in
the tank wherever the tank loses less, and heats the house ahead of the
demand when that costs less than the heat it will lose by then, for
example before a price peak. For a building with interior heat capacity
$`C`$ (J/K), heat loss coefficient $`K`$ (W/K) and a comfort band
$`\Delta T`$ (K), $`H_{cap} = C \Delta T / 3.6 \cdot 10^{6}`$ and, with
the time constant $`\tau = C / K / 3600`$ hours,
$`l_h = 100 \left(1 - e^{-1/\tau}\right)`$.

### Cooling

Nothing in the model is particular to heat: each store holds energy
above a reference, and each loses a share of it per hour. A chiller with
a chilled-water buffer, cooling a house, is the same problem read as
cold:

| Heating | Cooling |
|----|----|
| `heat_demand` $`Q_t`$: heat the house needs | Heat the house gains (sun, people, outdoor air), which the chiller has to remove |
| `cop` | EER of the chiller |
| $`S_t`$: heat in the tank above the inlet temperature | Cold in the buffer below its return temperature |
| $`R_t`$: heat in the house above its setpoint | Cold in the house below its setpoint: how far it is pre-cooled |
| $`R_t \ge 0`$ | The house is never warmer than its setpoint |
| `Hcap` | How far below the setpoint the house may be pre-cooled, as above with $`\Delta T`$ below it |
| `unmet_heat_kw` | Cooling that could not be delivered |

So the house is pre-cooled ahead of a price peak, for example on PV
power at midday ahead of the evening peak. A chiller without a buffer
runs with a very small tank (`Tcap = 0.05`, say). Some parts of the
model have no counterpart:

- Neither backup (`Pb`, `Pg`) has a cooling counterpart: leave both out.
- Only the sensible part of the cooling demand can be stored in the
  building. Dehumidification (the latent part) has to be served when it
  comes, so it is best left out of $`Q_t`$ and added to the static load.
- The house’s loss is a fixed share per hour. With the sun and the
  outdoor air behind most of the drift back to the setpoint, it is
  rougher for cooling than for heating.

### Soft comfort floor

Without a soft floor, a window where the compressor and the backup
heater cannot keep the tank above $`SOC_{min}`$ (a cold spell, a
compressor too small for the peak, a COP of 0 during a long defrost)
would have no solution at all. A real tank, in that case, keeps giving
heat: its water gets colder than the comfort temperature, down to the
temperature of the inlet water, and from there it gives no more. The
optimization does the same. When a window has no solution that holds the
floor, it is solved again with:

- the level between the inlet temperature and the top,
  $`0 \le S_t \le T_{cap} \frac{SOC_{max}}{100}`$;
- the depth below the floor,
  $`D_t \ge T_{cap} \frac{SOC_{min}}{100} - S_t`$, priced at
  $`20h / \Delta t`$ per kWh and slot;
- the end condition $`S_T \ge S_0`$ missed by $`R \ge 0`$ at the same
  price, so that a tank that has been drained does not have to be
  refilled by the end of the window at any cost.

**Every window has a solution** then. The **unmet heat** $`U_t`$ is the
**heat demand that is not served at the comfort floor**: the demand the
tank gives from below the comfort temperature, and the demand it cannot
serve at all once it is at the inlet temperature. It is a missing
energy, not a measure of discomfort: it is positive while the demand
takes the temperature down below the floor, and 0 again as soon as the
temperature stops falling, even if the tank is still below the floor
while it warms back up. With
$`\tilde S_t = S_{t-1} (1 - l/100)^{\Delta t} + (COP_t P_t + B_t + H_t - Q_t) \Delta t`$
the level the balance asks for (and $`S_t = \max(\tilde S_t, 0)`$ the
level the tank reaches):

``` math
U_t \, \Delta t = \min\left(Q_t \, \Delta t,\; \max\left(0,\; \min\left(T_{cap} \frac{SOC_{min}}{100},\; S_{t-1}\right) - \min\left(T_{cap} \frac{SOC_{min}}{100},\; \tilde S_t\right)\right)\right)
```

The second term is the drop of the level below the floor, where the part
of $`\tilde S_t`$ below 0 is the demand the tank cannot serve at all.
The first caps it at the heat demand of the slot, so **a slot without
heat demand has no unmet heat**: the heat that the standing loss takes
from below the floor is not a demand left unserved. Gaps smaller than a
rounding step of the power are carried to the next slots, and count in a
slot with heat demand once they add up beyond it.

This is the unmet heat that is reported. The message printed for a
window solved with the soft floor gives the solver’s own amount, which
only counts the demand not served at the inlet temperature, so it can be
lower.

So in terms of temperature: the backup heater runs when, with the
compressor at full power, the temperature of the tank would drop below
the comfort floor; and **heat is unmet when, even with the backup
heater, the demand takes the temperature below the comfort floor**, by
as much of the demand as was served from below it or not at all. The
temperature keeps falling with the demand, to the inlet temperature at
most. The unmet heat is a report: it is not part of the heat balance of
the tank.

The soft floor only enters the problem of a window when the window has
no solution that holds the floor. So, without a backup heater and with a
band that the compressor can hold, the problem is exactly the one
without it.

### Windows without heat demand

A tank is never charged when it has no heat to deliver. Where the heat
demand is 0 in every slot of a window (a space-heating tank in summer),
the tank is idle: it is left out of the problem, with no compressor and
no backup power, and its level only follows its standing loss, also
below its comfort floor. That loss is not unmet heat, since there is no
demand to serve. A PV surplus, a negative price or an export capacity
does not charge it. With several stores behind one compressor, the
others are still optimized, over the stores that are left; a window with
no store left is not solved. A tank with a house behind it is idle only
where the house may not hold heat for later demand either.

### Soft grid capacities

As for the
[battery](https://resourcefully-dev.github.io/flextools/articles/minimize_net_power.html#battery-optimization),
the grid import and export capacities are **soft**. When a window has no
solution that holds the band within them (e.g. a PV surplus above the
export capacity that a full tank cannot absorb, or an import capacity
too low to cover the heat demand), it is solved with the soft comfort
floor and with a penalised slack on each capacity, $`s^I_t`$ and
$`s^E_t`$:

``` math
L_t + P_t + B_t - G_t - s^I_t \le IC_t, \qquad G_t - L_t - P_t - B_t - s^E_t \le EC_t
```

The slack is bounded by how far the site already misses the capacity
without the optimization: for import, with the heat pump running its
static schedule $`LF_t`$; for export, with the heat pump off, since a
full tank cannot take any more heat:

``` math
0 \le s^I_t \le \max\left(0,\; L_t + LF_t - G_t - IC_t\right), \qquad
0 \le s^E_t \le \max\left(0,\; G_t - L_t - EC_t\right)
```

It costs $`10h`$ per kW in the objective, between the backup heater and
going below the comfort floor. So the solver uses the compressor and the
backup heater to their limits before missing a capacity, and misses an
import capacity before letting the tank cool below its floor. The heat
pump switched off, with the tank cooling, always fits these bounds, so
**every window has a solution**. When a capacity is still missed, a
message says so, and the net power $`L_t + P_t + B_t - G_t`$ shows
where.

Each kW and slot of slack costs the same, so where the heat pump cannot
avoid grid congestion over several slots, it is indifferent to how high
the congestion is in any one of them. With
`minimize_grid_congestion = "peak"`, as for the [battery’s cost
objective](https://resourcefully-dev.github.io/flextools/articles/minimize_cost.html#unavoidable-grid-congestion-volume-or-peak),
the window’s highest congestion step on each side is priced too, at
$`h`$ per kW ($`0.1 \cdot 10h`$), so the same kWh of congestion are
spread evenly over the congested slots. It applies on every objective,
only in the windows solved with slack.

## Results

[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
returns the compressor’s electric power $`P_t`$ (kW), one value per row
of `opt_data`, rounded to 2 decimals. Its attributes hold the rest of
the solution, one value per row as well:

| Attribute | Content |
|----|----|
| `backup_kw` | Power of the backup heater $`B_t`$ (kW electric, which is also kW thermal). 0 without a backup heater |
| `gas_backup_kw` | Only with `Pg > 0`: heat of the gas backup $`H_t`$ (kW thermal, not electricity) |
| `unmet_heat_kw` | Unmet heat $`U_t`$ (kW thermal): the heat demand of each slot that is served from below the comfort floor, or not at all. At most the heat demand, 0 where there is none or while the tank warms back up |
| `house_heat_kw` | Only with a house: heat the tank passes to the house $`F_t`$ (kW thermal), the tank’s demand |
| `house_level_kwh` | Only with a house: level of the house $`R`$ at the start of each slot (kWh thermal above its setpoint) |

The electric load of the heat pump is the returned power plus
`attr(P, "backup_kw")`. The level of the tank is not returned, but
[`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
computes it from the power and the backup heater (or the gas backup,
`attr(P, "gas_backup_kw")`, as its `backup`), stopping at the inlet
temperature.
[`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)
computes the unmet heat of any schedule, with the same definition: for
example, of the static schedule `flexible`, to compare it with the
optimized one. With a house, both take `attr(P, "house_heat_kw")` as the
tank’s `heat_demand`, and the house’s level follows from it exactly, so
its losses are $`\left(1 - (1 - l_h/100)^{\Delta t}\right)`$ times the
sum of `attr(P, "house_level_kwh")` before rounding.

OSQP sees the level as a fraction of the top of the band, so a small
tank is solved as easily as a large one, and a window it still stops on
at its iteration limit is solved once more with a fixed step size. A
window the solver fails on even then (a numerical failure, since every
window has a solution) runs the static schedule, with a message. With
`on_failure = "error"`, it stops with an error naming the window and the
solver status instead.

## Example

Package `flextools` provides an example data set of time-series energy
and prices profiles, `energy_profiles`. We will use three days of
January 2023 with 15-minute resolution, the building consumption as
static load and the solar PV production. The import prices of this data
set are sometimes negative, so we cap the export price at the import
price (a feed-in tariff that never pays more than importing costs).

The data set has no heat demand, so we build one with a morning and an
evening peak, around a base of 2 kW. The **second day is a cold
morning**: its morning peak reaches 12 kW, far above what the compressor
can deliver. The COP of the compressor is 3.2, and drops to 2.7 on the
cold day:

``` r

opt_data <- energy_profiles %>%
  filter(
    datetime >= dmy("09/01/2023", tz = "CET"),
    datetime < dmy("12/01/2023", tz = "CET")
  ) %>%
  mutate(
    day = as.integer(date(datetime) - dmy("09/01/2023")) + 1,
    hour = hour(datetime) + minute(datetime) / 60
  ) %>%
  transmute(
    datetime,
    production = solar,
    static = building,
    price_imported,
    price_exported = pmin(price_exported, price_imported),
    heat_demand = 2 +
      ifelse(
        day == 2,
        10 * exp(-((hour - 8) / 2)^2), # cold morning
        2.5 * exp(-((hour - 7.5) / 1.2)^2)
      ) +
      3 * exp(-((hour - 19) / 1.5)^2),
    cop = ifelse(day == 2, 2.7, 3.2),
    flexible = heat_demand / cop
  )

head(opt_data)
```

    ## # A tibble: 6 × 8
    ##   datetime            production static price_imported price_exported
    ##   <dttm>                   <dbl>  <dbl>          <dbl>          <dbl>
    ## 1 2023-01-09 00:00:00          0   1.65         0.0644          0.025
    ## 2 2023-01-09 00:15:00          0   1.64         0.0644          0.025
    ## 3 2023-01-09 00:30:00          0   1.63         0.0644          0.025
    ## 4 2023-01-09 00:45:00          0   1.62         0.0644          0.025
    ## 5 2023-01-09 01:00:00          0   1.61         0.0603          0.025
    ## 6 2023-01-09 01:15:00          0   1.57         0.0603          0.025
    ## # ℹ 3 more variables: heat_demand <dbl>, cop <dbl>, flexible <dbl>

The static schedule `flexible` is the heat pump following the heat
demand without any storage:

The heat pump has a 2 kW compressor and a **300 L tank** that can be
heated up to **55 °C**, with a **comfort floor at 30 °C**, refilled with
inlet water at **20 °C**. We convert them into the tank’s capacity and
comfort floor as described [above](#litres-and-temperatures):

``` r

volume <- 300 # L
T_in <- 20 # °C, inlet water
T_floor <- 30 # °C, comfort floor
T_max <- 55 # °C
kwh_per_degree <- volume * 4.186 / 3600 # kWh per °C

Tcap <- kwh_per_degree * (T_max - T_in)
SOCmin <- 100 * (T_floor - T_in) / (T_max - T_in)
c(Tcap = Tcap, SOCmin = SOCmin)
```

    ##     Tcap   SOCmin 
    ## 12.20917 28.57143

The tank always holds its 300 L, since the inlet water refills whatever
is drawn: it is its temperature that tells how much heat it holds. From
55 °C down to the 30 °C floor it can give 8.7 kWh at a comfortable
temperature, and 3.5 kWh more, colder, down to the 20 °C of the inlet
water. On the cold morning the compressor delivers at most
$`2.7 \cdot 2 = 5.4`$ kW of heat: not enough for the peak.

To show the results, a small helper gathers the compressor power, the
backup heater, the gas backup, the unmet heat and the temperature of the
tank (from the level that
[`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
computes, with the heat of either backup as its `backup`) for each
scenario:

``` r

tank_results <- function(opt_data, P) {
  gas <- attr(P, "gas_backup_kw") # only with a gas backup
  opt_data %>%
    mutate(
      P = P,
      B = attr(P, "backup_kw"),
      H = if (is.null(gas)) 0 else gas,
      U = attr(P, "unmet_heat_kw"),
      level = get_tank_level(
        P, heat_demand, cop,
        init = Tcap, time_resolution = 15,
        backup = B + H
      ),
      temperature = T_in + level / kwh_per_degree
    )
}

daily_totals <- function(results) {
  results %>%
    group_by(date = date(datetime)) %>%
    summarise(
      demand_kWh = sum(heat_demand) / 4,
      compressor_kWh = sum(P) / 4,
      backup_kWh = sum(B) / 4,
      gas_kWh = sum(H) / 4,
      unmet_kWh = sum(U) / 4,
      min_temp_C = min(temperature)
    )
}
```

### Without backup heater

First, the heat pump has no backup heater and minimizes the energy cost:

``` r

P <- add_tank_optimization(
  opt_data,
  opt_objective = "cost",
  Tcap = Tcap,
  Pc = 2,
  SOCmin = SOCmin
)
```

    ## Tank window starting 2023-01-10 00:00:00 CET solved with the soft floor and soft grid capacities: unmet heat 4.10 kWh, at most 4.10 kWh (the least any schedule leaves).

    ## ⚠️ Optimization warning: the heat demand takes the tank below its comfort floor in some slots, or is not served at all. That heat is unmet (attribute `unmet_heat_kw`).

``` r

results <- tank_results(opt_data, P)
daily_totals(results)
```

    ## # A tibble: 3 × 7
    ##   date       demand_kWh compressor_kWh backup_kWh gas_kWh unmet_kWh min_temp_C
    ##   <date>          <dbl>          <dbl>      <dbl>   <dbl>     <dbl>      <dbl>
    ## 1 2023-01-09       61.3           16.4          0       0      0          30.0
    ## 2 2023-01-10       91.4           32.3          0       0      7.58       20  
    ## 3 2023-01-11       61.3           19.2          0       0      0          30.0

On the first and the last day, the compressor heats the tank up to 55 °C
during the cheapest hours before each peak, and the tank covers the
peaks without dropping below 30 °C. On the cold morning the tank starts
full, and the compressor runs at full power through the peak, but the
temperature falls below the comfort floor at around 08:00 and down to
the inlet temperature (20 °C) at around 09:00, where the tank gives no
more heat. The **unmet heat** is the heat demand not served at 30 °C:
the demand the tank serves from below 30 °C, and the demand it cannot
serve at all at 20 °C. It follows how fast the temperature falls below
the floor, not how far below it is: it ends when the temperature stops
falling, at the end of the peak, while the compressor is still bringing
the tank back above its floor.

### With a backup heater

Now the heat pump also has a **1.5 kW backup heater** (`Pb = 1.5`):

``` r

P_backup <- add_tank_optimization(
  opt_data,
  opt_objective = "cost",
  Tcap = Tcap,
  Pc = 2,
  SOCmin = SOCmin,
  Pb = 1.5
)
```

    ## Tank window starting 2023-01-10 00:00:00 CET solved with the soft floor and soft grid capacities: unmet heat 0.00 kWh, at most 0.00 kWh (the least any schedule leaves).

    ## ⚠️ Optimization warning: the heat demand takes the tank below its comfort floor in some slots, or is not served at all. That heat is unmet (attribute `unmet_heat_kw`).

``` r

results_backup <- tank_results(opt_data, P_backup)
daily_totals(results_backup)
```

    ## # A tibble: 3 × 7
    ##   date       demand_kWh compressor_kWh backup_kWh gas_kWh unmet_kWh min_temp_C
    ##   <date>          <dbl>          <dbl>      <dbl>   <dbl>     <dbl>      <dbl>
    ## 1 2023-01-09       61.3           16.4      0.005       0      0          30.0
    ## 2 2023-01-10       91.4           31.4      6.76        0      1.94       24.4
    ## 3 2023-01-11       61.3           19.2      0.015       0      0          30.0

The compressor runs as before, and the **backup heater switches on**
when the compressor at full power can no longer keep the tank above the
comfort floor during the cold morning. The optimization looks ahead: it
starts the backup heater as soon as the peak starts, rather than when
the tank reaches 30 °C, because the heat it adds early is kept in the
tank for later. The tank now reaches its comfort floor later, at around
08:45, and **only then is heat unmet**: the tank cools to about 24 °C,
and the unmet heat is the part of the demand that, on top of the
compressor and the backup heater, it serves from below 30 °C. It stops
when the temperature reaches its lowest point. Right after the peak, the
backup heater keeps running with the compressor until the tank is back
above its floor. On the first and the last day the compressor suffices,
and the backup heater stays off even though it could run in cheaper
hours.

With a larger backup heater (e.g. `Pb = 3`), the tank stays above its
floor and the unmet heat disappears altogether.

### A hybrid heat pump with priced gas

A hybrid heat pump has a gas boiler next to its compressor instead of a
backup heater: here a **10 kW boiler** (`Pg = 10`). Without `gas_price`,
the boiler is a last resort, like the backup heater (see [Gas
backup](#gas-backup)). With `gas_price`, the cost objective weighs the
boiler’s heat against the compressor’s (see [Priced gas](#priced-gas)).
The import prices of the data set are wholesale prices, so we price the
boiler’s heat on the same footing, at **0.05 €/kWh** of heat (the gas it
burns for it, at its efficiency). A kWh of compressor heat costs
$`PI_t / COP_t`$, so the boiler’s heat is the cheaper wherever the
import price is above $`0.05 \cdot COP_t`$: 0.16 €/kWh at a COP of 3.2,
and 0.135 €/kWh on the cold day, at a COP of 2.7.

``` r

gas_price <- 0.05 # €/kWh of heat

P_hybrid <- add_tank_optimization(
  opt_data,
  opt_objective = "cost",
  Tcap = Tcap,
  Pc = 2,
  SOCmin = SOCmin,
  Pg = 10,
  gas_price = gas_price
)
results_hybrid <- tank_results(opt_data, P_hybrid)
daily_totals(results_hybrid)
```

    ## # A tibble: 3 × 7
    ##   date       demand_kWh compressor_kWh backup_kWh gas_kWh unmet_kWh min_temp_C
    ##   <date>          <dbl>          <dbl>      <dbl>   <dbl>     <dbl>      <dbl>
    ## 1 2023-01-09       61.3           13.4          0  9.81           0       30.0
    ## 2 2023-01-10       91.4           14.1          0 53.4            0       30.0
    ## 3 2023-01-11       61.3           19.2          0  0.0075         0       30.0

The price decides where the heat comes from. In the plot below, the
compressor’s and the boiler’s heat are stacked against the heat demand,
and the import price against the price above which the boiler is the
cheaper ($`0.05 \cdot COP_t`$):

On the cold day, at a COP of 2.7, the import price stays above the
break-even from 06:00 to 18:00, and **the boiler takes over** through
those hours, the morning peak included: the compressor heats the tank at
night, below 0.11 €/kWh, stops at 05:00, and only runs again from 18:00,
when the price drops below 0.135 €/kWh. Together they cover the 12 kW
peak, so no heat is unmet. On the first day, at a COP of 3.2, the
compressor heats the tank during the cheap night, the tank covers most
of the morning, and the boiler only tops it up at 08:00 and through the
evening peak at 18:00 and 19:00, where the price is above 0.16 €/kWh. On
the last day the price only touches the break-even, and the compressor,
which fills the tank at night at prices close to 0, does it all.

To see what pricing the gas changes, we run the same hybrid heat pump
without `gas_price`, and compare the cost of each day: the electricity
imported (minus the exported) and the gas.

``` r

P_unpriced <- add_tank_optimization(
  opt_data,
  opt_objective = "cost",
  Tcap = Tcap,
  Pc = 2,
  SOCmin = SOCmin,
  Pg = 10
)

daily_cost <- function(results) {
  results %>%
    mutate(net = static + P + B - production) %>%
    group_by(date = date(datetime)) %>%
    summarise(
      gas_kWh = sum(H) / 4,
      electricity_EUR = sum(pmax(net, 0) * price_imported - pmax(-net, 0) * price_exported) / 4,
      gas_EUR = gas_kWh * gas_price,
      total_EUR = electricity_EUR + gas_EUR
    ) %>%
    mutate(across(where(is.numeric), function(x) round(x, 2)))
}

bind_rows(
  unpriced = daily_cost(tank_results(opt_data, P_unpriced)),
  priced = daily_cost(results_hybrid),
  .id = "gas"
)
```

    ## # A tibble: 6 × 6
    ##   gas      date       gas_kWh electricity_EUR gas_EUR total_EUR
    ##   <chr>    <date>       <dbl>           <dbl>   <dbl>     <dbl>
    ## 1 unpriced 2023-01-09    0              11.8     0        11.8 
    ## 2 unpriced 2023-01-10    7.6            13.0     0.38     13.4 
    ## 3 unpriced 2023-01-11    0.02            8.72    0         8.72
    ## 4 priced   2023-01-09    9.81           11.2     0.49     11.7 
    ## 5 priced   2023-01-10   53.4            10.2     2.67     12.9 
    ## 6 priced   2023-01-11    0.01            8.72    0         8.72

Without a price, the boiler is a last resort: it only runs on the cold
morning, for the 7.6 kWh that the compressor and the tank cannot
deliver, as the backup heater did. With the price, it burns gas for 53.4
kWh of heat on the cold day and 9.8 kWh on the first, and the
electricity bill of the site falls by more than the gas costs: 33.33 €
instead of 33.83 € over the three days, the building’s consumption
included. Above a gas price of 0.082 €/kWh, the highest import price
over the lowest COP, the compressor’s heat is the cheaper in every slot,
and the boiler runs for the same 7.6 kWh as without the price.
