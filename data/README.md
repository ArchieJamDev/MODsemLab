# Bundled dataset

`modsemlab_demands.csv`: 500 simulated employees, 18 items on a 1 to 7 scale
(CC0 1.0). `data-raw/simulate_demands.R` rebuilds it.

| Items | Construct |
| --- | --- |
| `dem1`–`dem3` | Job demands |
| `sup1`–`sup3` | Support |
| `aut1`–`aut3` | Autonomy |
| `exh1`–`exh3` | Exhaustion |
| `eng1`–`eng3` | Engagement |
| `tur1`–`tur3` | Turnover intention |

Population model, standardized latent variables:

- exhaustion = .45 demands − .30 support − .20 demands × support
- engagement = .40 autonomy − .20 autonomy² − .30 exhaustion
- turnover = .50 exhaustion

One sample does not reproduce the population values exactly.
