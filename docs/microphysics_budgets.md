# Microphysics budget output

This note describes how RAMS outputs the microphysics budget processes on this
branch. It replaces an older convention, and the old variable names no longer
exist.

## Summary

- `IMBUDGET` (0 to 3) chooses which budget processes are computed. That part has
  not changed.
- Each process is written as an **instantaneous rate**, named `<NAME>R`. For
  example, `VAPLIQR` is vapor deposition onto liquid, in kg/kg/s.
- When `IMBUDGETACC = 1`, each process is also written as a **run total**, named
  `ACC<NAME>`. For example, `ACCVAPLIQ` is in kg/kg. The run totals behave like
  `ACCPR`: they start at zero and never reset.
- No budget value depends on `FRQSTATE`, `FRQLITE` or any other output frequency.

`IMBUDGETACC` belongs in the `$MODEL_OPTIONS` namelist next to `IMBUDGET`.
Like every RAMSIN key, it must be present:

```
   IMBUDGET    = 3,   ! Micro budgets: 0=Off,1=partial,2=all,3=all+dust/regen
   IMBUDGETACC = 0,   ! Micro budget run totals (ACC*): 0=off, 1=on
```

## Units

| Kind of process | Rate `<NAME>R` | Run total `ACC<NAME>` |
|---|---|---|
| Mass transfers (`VAPLIQ`, `RIMECLD`, `NUCCLDR`, ...) | kg/kg/s | kg/kg |
| Number transfers (`NUCCLDC`, `REGEN_AERO*_N`, ...) | #/kg/s | #/kg |
| Latent heating (`LATHEATVAP`, `LATHEATFRZ`) | K/s (of theta or temperature, per `LHRTHETA`) | K |

A rate is the amount the process added during the most recent model step,
divided by the step length. It therefore describes the state at the output
time. It is not a mean over the output interval.

## How it works

The bulk microphysics works on one column at a time. Each process adds its
increments to a per-column work vector, such as `xvapliq` (see `micphys.f90`).

1. `range_check()` (`mic_misc.f90`) sets every work vector to zero at the start
   of every step.
2. The microphysics routines add each increment to the work vector. These
   routines have not changed.
3. `copyback()` (`mic_driv.f90`) calls `store_budget_rate()`, which stores
   `x<name> / dtlt` in `micro%<name>r`.
4. When `IMBUDGETACC = 1`, `copyback()` also calls `add_to_budget_total()`, which
   adds `x<name>` to `micro%acc<name>`.

Two other groups of budgets use the same pattern at the grid level:

- **Aerosol regeneration** (`REGEN_AERO*_NR/_MR`) has two producers within one
  step, and the arrays accumulate across both:
  1. `vapflux()` (`mic_vap.f90`) returns aerosol as hydrometeors evaporate,
     whether the evaporation is partial or complete. It fills the per-column
     vectors `xregenaero1n/1m/2n/2m`, which `copyback()` adds to the arrays
     through `add_to_regen_budget()`. This is the larger of the two sources.
  2. `adj1()` (`mic_adj.f90`) restores what is left in a hydrometeor category
     driven below `rxmin` by some route other than evaporation, such as
     collection or melting. It writes the arrays directly. `negadj1` calls
     `adj1` twice per step, before and after the microphysics.

  `timestep()` (`rtimh.f90`) calls `regen_budget_step_start()` before the first
  `negadj1` to zero the arrays. It calls `regen_budget_step_finish()` after the
  second, which adds the step's total to the run totals, divides by `dtlt`, and
  sets the below-ground level from level 2. Both are in `mic_adj.f90`.

  Before September 2026 only the `adj1` producer was counted, so these
  variables reported a small residue rather than the regeneration source.
  Output written before that date understates regeneration.
- **Bin microphysics** (`LEVEL = 4`) adds increments directly to
  `micro%<name>r`. `zero_budgets()` zeroes those arrays each step, and
  `finish_bin_budgets()` converts them after `micro_proc()`. Both routines are
  in `micro_bin/microphysics.f90`.

The run-total arrays exist only when `IMBUDGETACC = 1`. Any code that reads one
must check `allocated()` first.

## Old names and new names

This branch is upstream RAMS (6.4.00 and later) with the cumulus_main
changes rebased on top. Upstream renamed and split many budget processes, so
the process list below is upstream's. Each upstream total `<NAME>T` was reset
after every state-file write, and the old `LATHEATVAP` and `LATHEATFRZ` were in
K per step. They are replaced as follows:

| Upstream output | Rate (always, when gated on) | Run total (IMBUDGETACC=1) | Gate |
|---|---|---|---|
| `LATHEATVAP` (K/step) and `LATHEATVAPT` | `LATHEATVAPR` | `ACCLATHEATVAP` | IMBUDGET>=1 |
| `LATHEATFRZ` (K/step) and `LATHEATFRZT` | `LATHEATFRZR` | `ACCLATHEATFRZ` | IMBUDGET>=1 |
| `NUCCLDRT` | `NUCCLDRR` | `ACCNUCCLDR` | IMBUDGET>=1 |
| `NUCCLDCT` | `NUCCLDCR` | `ACCNUCCLDC` | IMBUDGET>=1 |
| `NUCICERT` | `NUCICERR` | `ACCNUCICER` | IMBUDGET>=1 |
| `NUCICECT` | `NUCICECR` | `ACCNUCICEC` | IMBUDGET>=1 |
| `VAPLIQT` | `VAPLIQR` | `ACCVAPLIQ` | IMBUDGET>=1 |
| `VAPICET` | `VAPICER` | `ACCVAPICE` | IMBUDGET>=1 |
| `EVAPLIQT` | `EVAPLIQR` | `ACCEVAPLIQ` | IMBUDGET>=1 |
| `EVAPICET` | `EVAPICER` | `ACCEVAPICE` | IMBUDGET>=1 |
| `MELT2LIQTHERMT` | `MELT2LIQTHERMR` | `ACCMELT2LIQTHERM` | IMBUDGET>=1 |
| `MELT2RAINCOLT` | `MELT2RAINCOLR` | `ACCMELT2RAINCOL` | IMBUDGET>=1 |
| `MELTVAPT` | `MELTVAPR` | `ACCMELTVAP` | IMBUDGET>=1 |
| `MELTCOLMELTT` | `MELTCOLMELTR` | `ACCMELTCOLMELT` | IMBUDGET>=1 |
| `FREEZVAPT` | `FREEZVAPR` | `ACCFREEZVAP` | IMBUDGET>=1 |
| `FREEZCOLMELTT` | `FREEZCOLMELTR` | `ACCFREEZCOLMELT` | IMBUDGET>=1 |
| `FREEZICENUCT` | `FREEZICENUCR` | `ACCFREEZICENUC` | IMBUDGET>=1 |
| `CLD2RAINT` | `CLD2RAINR` | `ACCCLD2RAIN` | IMBUDGET>=1 |
| `CLD2DRIZT` | `CLD2DRIZR` | `ACCCLD2DRIZ` | IMBUDGET>=1 |
| `DRZ2RAINT` | `DRZ2RAINR` | `ACCDRZ2RAIN` | IMBUDGET>=1 |
| `RIMECLDT` | `RIMECLDR` | `ACCRIMECLD` | IMBUDGET>=1 |
| `RIMEDRZT` | `RIMEDRZR` | `ACCRIMEDRZ` | IMBUDGET>=1 |
| `RIMERAINT` | `RIMERAINR` | `ACCRIMERAIN` | IMBUDGET>=1 |
| `AGGRSELFPRIST` | `AGGRSELFPRISR` | `ACCAGGRSELFPRIS` | IMBUDGET>=1 |
| `AGGRSELFSNOWT` | `AGGRSELFSNOWR` | `ACCAGGRSELFSNOW` | IMBUDGET>=1 |
| `AGGRPSPRIST` | `AGGRPSPRISR` | `ACCAGGRPSPRIS` | IMBUDGET>=1 |
| `AGGRPSSNOWT` | `AGGRPSSNOWR` | `ACCAGGRPSSNOW` | IMBUDGET>=1 |
| `RAINBREAKUPT` | `RAINBREAKUPR` | `ACCRAINBREAKUP` | IMBUDGET>=1 |
| `CLDSIPHMT` | `CLDSIPHMR` | `ACCCLDSIPHM` | IMBUDGET>=1 |
| `DRZSIPHMT` | `DRZSIPHMR` | `ACCDRZSIPHM` | IMBUDGET>=1 |
| `RAINSHEDT` | `RAINSHEDR` | `ACCRAINSHED` | IMBUDGET>=1 |
| `INUCHOMRT` | `INUCHOMRR` | `ACCINUCHOMR` | IMBUDGET>=2 |
| `INUCCONTRT` | `INUCCONTRR` | `ACCINUCCONTR` | IMBUDGET>=2 |
| `INUCIFNRT` | `INUCIFNRR` | `ACCINUCIFNR` | IMBUDGET>=2 |
| `INUCHAZRT` | `INUCHAZRR` | `ACCINUCHAZR` | IMBUDGET>=2 |
| `INUCHOMCT` | `INUCHOMCR` | `ACCINUCHOMC` | IMBUDGET>=2 |
| `INUCCONTCT` | `INUCCONTCR` | `ACCINUCCONTC` | IMBUDGET>=2 |
| `INUCIFNCT` | `INUCIFNCR` | `ACCINUCIFNC` | IMBUDGET>=2 |
| `INUCHAZCT` | `INUCHAZCR` | `ACCINUCHAZC` | IMBUDGET>=2 |
| `VAPCLDT` | `VAPCLDR` | `ACCVAPCLD` | IMBUDGET>=2 |
| `VAPRAINT` | `VAPRAINR` | `ACCVAPRAIN` | IMBUDGET>=2 |
| `VAPPRIST` | `VAPPRISR` | `ACCVAPPRIS` | IMBUDGET>=2 |
| `VAPSNOWT` | `VAPSNOWR` | `ACCVAPSNOW` | IMBUDGET>=2 |
| `VAPAGGRT` | `VAPAGGRR` | `ACCVAPAGGR` | IMBUDGET>=2 |
| `VAPGRAUT` | `VAPGRAUR` | `ACCVAPGRAU` | IMBUDGET>=2 |
| `VAPHAILT` | `VAPHAILR` | `ACCVAPHAIL` | IMBUDGET>=2 |
| `VAPDRIZT` | `VAPDRIZR` | `ACCVAPDRIZ` | IMBUDGET>=2 |
| `EVAPCLDT` | `EVAPCLDR` | `ACCEVAPCLD` | IMBUDGET>=2 |
| `EVAPRAINT` | `EVAPRAINR` | `ACCEVAPRAIN` | IMBUDGET>=2 |
| `EVAPPRIST` | `EVAPPRISR` | `ACCEVAPPRIS` | IMBUDGET>=2 |
| `EVAPSNOWT` | `EVAPSNOWR` | `ACCEVAPSNOW` | IMBUDGET>=2 |
| `EVAPAGGRT` | `EVAPAGGRR` | `ACCEVAPAGGR` | IMBUDGET>=2 |
| `EVAPGRAUT` | `EVAPGRAUR` | `ACCEVAPGRAU` | IMBUDGET>=2 |
| `EVAPHAILT` | `EVAPHAILR` | `ACCEVAPHAIL` | IMBUDGET>=2 |
| `EVAPDRIZT` | `EVAPDRIZR` | `ACCEVAPDRIZ` | IMBUDGET>=2 |
| `MELTPRISTHMT` | `MELTPRISTHMR` | `ACCMELTPRISTHM` | IMBUDGET>=2 |
| `MELTSNOWTHMT` | `MELTSNOWTHMR` | `ACCMELTSNOWTHM` | IMBUDGET>=2 |
| `MELTAGGRTHMT` | `MELTAGGRTHMR` | `ACCMELTAGGRTHM` | IMBUDGET>=2 |
| `MELTGRAUTHMT` | `MELTGRAUTHMR` | `ACCMELTGRAUTHM` | IMBUDGET>=2 |
| `MELTHAILTHMT` | `MELTHAILTHMR` | `ACCMELTHAILTHM` | IMBUDGET>=2 |
| `MELTPRISCOLT` | `MELTPRISCOLR` | `ACCMELTPRISCOL` | IMBUDGET>=2 |
| `MELTSNOWCOLT` | `MELTSNOWCOLR` | `ACCMELTSNOWCOL` | IMBUDGET>=2 |
| `MELTAGGRCOLT` | `MELTAGGRCOLR` | `ACCMELTAGGRCOL` | IMBUDGET>=2 |
| `MELTGRAUCOLT` | `MELTGRAUCOLR` | `ACCMELTGRAUCOL` | IMBUDGET>=2 |
| `MELTHAILCOLT` | `MELTHAILCOLR` | `ACCMELTHAILCOL` | IMBUDGET>=2 |
| `RIMECLDSNOWT` | `RIMECLDSNOWR` | `ACCRIMECLDSNOW` | IMBUDGET>=2 |
| `RIMECLDAGGRT` | `RIMECLDAGGRR` | `ACCRIMECLDAGGR` | IMBUDGET>=2 |
| `RIMECLDGRAUT` | `RIMECLDGRAUR` | `ACCRIMECLDGRAU` | IMBUDGET>=2 |
| `RIMECLDHAILT` | `RIMECLDHAILR` | `ACCRIMECLDHAIL` | IMBUDGET>=2 |
| `RIMEDRZSNOWT` | `RIMEDRZSNOWR` | `ACCRIMEDRZSNOW` | IMBUDGET>=2 |
| `RIMEDRZAGGRT` | `RIMEDRZAGGRR` | `ACCRIMEDRZAGGR` | IMBUDGET>=2 |
| `RIMEDRZGRAUT` | `RIMEDRZGRAUR` | `ACCRIMEDRZGRAU` | IMBUDGET>=2 |
| `RIMEDRZHAILT` | `RIMEDRZHAILR` | `ACCRIMEDRZHAIL` | IMBUDGET>=2 |
| `RIMERAINPRIST` | `RIMERAINPRISR` | `ACCRIMERAINPRIS` | IMBUDGET>=2 |
| `RIMERAINSNOWT` | `RIMERAINSNOWR` | `ACCRIMERAINSNOW` | IMBUDGET>=2 |
| `RIMERAINAGGRT` | `RIMERAINAGGRR` | `ACCRIMERAINAGGR` | IMBUDGET>=2 |
| `RIMERAINGRAUT` | `RIMERAINGRAUR` | `ACCRIMERAINGRAU` | IMBUDGET>=2 |
| `RIMERAINHAILT` | `RIMERAINHAILR` | `ACCRIMERAINHAIL` | IMBUDGET>=2 |
| `DUST1CLDRT` | `DUST1CLDRR` | `ACCDUST1CLDR` | IMBUDGET=3, IDUST>=1 |
| `DUST2CLDRT` | `DUST2CLDRR` | `ACCDUST2CLDR` | IMBUDGET=3, IDUST>=1 |
| `DUST1DRZRT` | `DUST1DRZRR` | `ACCDUST1DRZR` | IMBUDGET=3, IDUST>=1 |
| `DUST2DRZRT` | `DUST2DRZRR` | `ACCDUST2DRZR` | IMBUDGET=3, IDUST>=1 |
| `REGEN1CLDRT` | `REGEN1CLDRR` | `ACCREGEN1CLDR` | IMBUDGET=3, ICCNLEV>=2 |
| `REGEN2CLDRT` | `REGEN2CLDRR` | `ACCREGEN2CLDR` | IMBUDGET=3, ICCNLEV>=2 |
| `REGEN1DRZRT` | `REGEN1DRZRR` | `ACCREGEN1DRZR` | IMBUDGET=3, ICCNLEV>=2 |
| `REGEN2DRZRT` | `REGEN2DRZRR` | `ACCREGEN2DRZR` | IMBUDGET=3, ICCNLEV>=2 |
| `AGGREGATET` | `AGGREGATER` | `ACCAGGREGATE` | LEVEL=4 only |
| `MELTICET` | `MELTICER` | `ACCMELTICE` | LEVEL=4 only |
| `REGEN_AERO1_DN`, `_DM` (cumulus_main only) | `REGEN_AERO1_NR`, `_MR` | `ACCREGEN_AERO1_N`, `_M` | IMBUDGET>=1, ICCNLEV>=2 |
| `REGEN_AERO2_DN`, `_DM` (cumulus_main only) | `REGEN_AERO2_NR`, `_MR` | `ACCREGEN_AERO2_N`, `_M` | IMBUDGET>=1, ICCNLEV>=2 |

The bin microphysics allocates only a subset of these processes. See the
`level == 4` block of `alloc_micro()` in `mem_micro.f90` for the exact set.
Upstream's own definitions of each process are in
`RAMS-VariableList-v6.4.00.pdf`.

### Names used on cumulus_main (and in output written by its builds)

Analysis code written for cumulus_main output uses the left column. The
right column gives the output on this branch. "Split" means upstream
divides the old process into the parts listed, so the old rate is their sum
only where the parts do not overlap; check the definitions before summing.

| cumulus_main rate | This branch |
|---|---|
| `ICE2RAINR` | split: `MELT2LIQTHERMR`, `MELT2RAINCOLR` |
| `FREEZINGR` | split: `FREEZVAPR`, `FREEZCOLMELTR`, `FREEZICENUCR` |
| `MELTINGR` | split: `MELTVAPR`, `MELTCOLMELTR` |
| `MELTICER` | bulk: split as `ICE2RAINR`; bin: `MELTICER` |
| `RAIN2ICER` | `RIMERAINR` |
| `AGGREGATER` | bulk: split: `AGGRSELFPRISR`, `AGGRSELFSNOWR`, `AGGRPSPRISR`, `AGGRPSSNOWR`; bin: `AGGREGATER` |
| `MELTPRISR`, `MELTSNOWR`, `MELTAGGRR`, `MELTGRAUR`, `MELTHAILR` | split: `MELT<X>THMR` (thermal melting) and `MELT<X>COLR` (melting in collisions), with `<X>` = `PRIS`, `SNOW`, `AGGR`, `GRAU`, `HAIL` |
| `RAIN2PRR`, `RAIN2SNR`, `RAIN2AGR`, `RAIN2GRR`, `RAIN2HAR` | `RIMERAINPRISR`, `RIMERAINSNOWR`, `RIMERAINAGGRR`, `RIMERAINGRAUR`, `RIMERAINHAILR` |
| `AGGRPRISSNOWR` | split: `AGGRPSPRISR`, `AGGRPSSNOWR` |
| every other rate (`VAPLIQR`, `NUCICERR`, `RIMECLDHAILR`, `SIPNUMR`, `HNEW*R`, `PSXFER*R`, ...) | unchanged |

## Rime splinters, new hailstones and new graupel

`IMBUDGET>=2` also writes how many ice particles three processes create. None
had any output before. Each rate has an `ACC<NAME>` run total, as above.

| Rate | Units | What it counts |
|---|---|---|
| `SIPNUMR` | #/kg/s | Rime splinters: pristine ice made when ice rimes cloud droplets at −3 to −8 °C (Hallett–Mossop). |
| `SIPMASSR` | kg/kg/s | Mass of those splinters, taken from the cloud water. |
| `HNEWNR` | #/kg/s | New hailstones, by every route. |
| `HNEWNPRISR`, `HNEWMPRISR` | #/kg/s, kg/kg/s | New hailstones and their mass from rain that collects pristine ice (Ferrier 1994 frozen drops). |
| `HNEWNSNOWR`, `HNEWMSNOWR` | #/kg/s, kg/kg/s | The same, rain that collects snow. |
| `HNEWNAGGRR`, `HNEWMAGGRR` | #/kg/s, kg/kg/s | The same, rain that collects aggregates. |
| `HNEWNGRAUR`, `HNEWMGRAUR` | #/kg/s, kg/kg/s | The same, rain that collects graupel. |
| `HNEWNRIMER`, `HNEWMRIMER` | #/kg/s, kg/kg/s | Graupel that keeps rimed liquid and moves to hail. |
| `GNEWNR` | #/kg/s | New graupel, by every route. |
| `GNEWNPRISR`, `GNEWMPRISR` | #/kg/s, kg/kg/s | New graupel and its mass from rain that collects pristine ice, where the mixed density falls in the graupel range. |
| `GNEWNSNOWR`, `GNEWMSNOWR` | #/kg/s, kg/kg/s | The same, rain that collects snow. |
| `GNEWNAGGRR`, `GNEWMAGGRR` | #/kg/s, kg/kg/s | The same, rain that collects aggregates. |
| `GNEWNRIMER`, `GNEWMRIMER` | #/kg/s, kg/kg/s | Snow or aggregates that keep rimed liquid and move to graupel. |
| `PSXFERMR` | kg/kg/s | Mass that `psxfer()` moves from pristine ice to snow as crystals grow by vapor deposition. Negative when snow that sublimates moves back to pristine ice. |
| `PSXFERNPRISR` | #/kg/s | Pristine-ice number that `psxfer()` removes (negative: adds). |
| `PSXFERNSNOWR` | #/kg/s | Snow number that `psxfer()` adds (negative: removes). |

`PSXFERNPRISR` and `PSXFERNSNOWR` are separate because `psxfer()` need not
conserve number. When the pristine mean mass exceeds its upper limit, the
routine resets pristine number to its value before the transfer, and it still
adds particles to snow. These rates are the net changes over each call, and
`psxfer()` runs once per step, after collection. (Before the audit fix
MICD-3 it ran twice, so `PSXFER*R` from the control build is about twice
the transfer of this build.)

The mass of a new hailstone is the rain plus the ice that freeze into it.

The rates come from two places, and the difference matters:

- `SIPNUMR`, `SIPMASSR`, `HNEWNR` and `GNEWNR` are read in `colxfers()`
  (`mic_coll.f90`) after its limiters. A limiter scales down transfers that
  would remove more of a category than exists. These three rates are therefore
  what the model applied.
- The per-route rates are recorded where each collision is computed (`col3()`,
  `auto_accret_ice()`, `col2()`), before those limiters. Where a limiter acts,
  the routes can add up to slightly more than `HNEWNR`.

`ISIP` (in `$MODEL_OPTIONS`) switches rime splintering off when set to 0.
It gates both splinter code paths, `auto_accret_ice()` (`IRIME=1`) and
`col2()` (`IRIME=0`). Rime splintering is the only secondary ice process in
RAMS. With `ISIP=0`, `SIPNUMR` and `SIPMASSR` stay zero.

The splinter number is the number per kilogram of air that RAMS adds to
pristine ice. On this branch the audit fixes P3 and P4 convert the splinter
formula's per-cubic-metre result to per kilogram, so `SIPNUMR` is in #/kg/s.
(On the control build and on cumulus_main, the transfer added a
per-cubic-metre number to a per-kilogram field, and `SIPNUMR` reports that
mismatched number.)

Hail also starts when supercooled raindrops freeze by immersion freezing
(`icenuc()`, IIFN=3). The audit fix NUC-2 sends those frozen drops to hail
(graupel when hail is off) instead of pristine ice. That route is not a
collision, so `HNEWNR` and `GNEWNR` do not count it.

These diagnostics only read the transfer arrays and fill their own arrays, so
they do not change the simulation.

## Adding a new budget process

1. Add its base name to the declaration lists in `mem_micro.f90`: `<name>r` and
   `acc<name>`.
2. Allocate `<name>r` under the right `IMBUDGET` gate. Allocate `acc<name>` under
   the same gate combined with `imbudgetacc==1`.
3. Register both arrays with `vtables2`, and add both to `dealloc_micro()`.
4. Declare the work vector `x<name>` in `micphys.f90`, and zero it in
   `range_check()`.
5. Call `store_budget_rate()` and `add_to_budget_total()` for it in
   `copyback()`.
6. Add both arrays to `zero_micro_budget_point()` (`rbnd_nonscalar.f90`).
