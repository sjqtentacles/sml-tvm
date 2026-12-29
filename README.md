# sml-tvm

[![CI](https://github.com/sjqtentacles/sml-tvm/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-tvm/actions/workflows/ci.yml)

Time value of money (TVM) financial math in pure Standard ML — present and
future value of a single sum, net present value (`npv`) and internal rate of
return (`irr`) of a cash-flow stream, the level amortizing payment (`pmt`), and
the period-by-period amortization schedule. No FFI, no external dependencies,
and **deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Status

- 65 assertions, green on MLton and Poly/ML.
- Basis library only; no vendored dependencies, builds standalone.
- Pure and deterministic across compilers: no FFI, no wall-clock, no ambient
  randomness, no threads. Every iterative routine (`irr`) runs a fixed number
  of bisection steps against a fixed tolerance, so results are byte-identical
  across runs, machines, and compilers.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-tvm
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-tvm/... (via smlpkg)
in
  ...
end
```

This brings `structure Tvm` into scope.

## Quick start

```sml
(* single sum: rate is per-period decimal (0.05 = 5%), n is whole periods *)
val f = Tvm.fv { rate = 0.05, n = 10, pv = 1000.0 }   (* 1628.89... *)
val p = Tvm.pv { rate = 0.05, n = 10, fv = 1000.0 }   (*  613.91... *)

(* a project: outlay at t=0, inflows at t=1,2,3,4 *)
val project = [~1000.0, 300.0, 400.0, 500.0, 600.0]
val v = Tvm.npv 0.10 project                          (* 388.77... *)
val r = Tvm.irr project                               (* SOME 0.2489... *)

(* a loan: level payment + full amortization schedule *)
val loan = { rate = 0.05, n = 12, pv = 10000.0 }
val pay  = Tvm.pmt loan                               (* 1128.25... *)
val rows = Tvm.amortization loan                      (* 12 rows; final bal ~0 *)
```

## API (`signature TVM`)

```sml
(* present value of a single future sum:  fv / (1 + rate)^n *)
val pv : { rate : real, n : int, fv : real } -> real

(* future value of a single present sum:  pv * (1 + rate)^n *)
val fv : { rate : real, n : int, pv : real } -> real

(* net present value; cash flows at t = 0,1,2,...  (t=0 undiscounted) *)
val npv : real -> real list -> real

(* internal rate of return; NONE if no sign change / no root found *)
val irr : real list -> real option

(* level payment that amortizes pv over n periods *)
val pmt : { rate : real, n : int, pv : real } -> real

(* full amortization schedule: one row per period (1..n) *)
val amortization :
  { rate : real, n : int, pv : real }
  -> { payment : real, interest : real, principal : real, balance : real } list
```

### Conventions

- **`rate`** is the periodic rate as a decimal (`0.05` = 5% per period), not a
  percentage; **`n`** is a count of whole periods.
- **Discounting** uses the compound factor `(1 + rate)^n`. A **zero rate**
  degrades gracefully: `pv = fv`, `fv = pv`, and `pmt = pv / n`.
- **`npv rate cfs`** treats `cfs` as flows at `t = 0, 1, 2, ...`; the `t = 0`
  flow is **not** discounted, matching the spreadsheet
  `NPV(rate, cf0, cf1, ...)` convention. The empty stream has NPV `0`.
- **`irr cfs`** finds the `r` with `npv r cfs = 0` by bracketing a sign change
  over a fixed rate grid and bisecting a fixed number of steps. It returns
  `NONE` when the stream has no sign change (so no root can be bracketed) or no
  root is found in the search range; otherwise `SOME r`.
- **`pmt`** returns a positive payment for a positive `pv` (the amount to pay
  each period to retire a loan of `pv`). The **amortization** schedule's
  payments sum to `pv + total interest`, the principal repayments sum to `pv`,
  and the final `balance` is `~0` by construction.
- **`Domain`** is raised for a `rate` that is not finite or is `-1` (-100%) or
  below, by `pmt` when `n <= 0`, and by `amortization` when `n < 0` (`n = 0`
  gives an empty schedule). The one exception is `fv` at exactly `-1` with
  `n >= 0`, which is a total loss.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite (65 assertions) seeded with
closed-form vectors: textbook PV/FV figures and their round-trip identity
(`fv ∘ pv = id`), an NPV hand-computed by discounting each flow independently,
IRR recovered from streams *constructed* to have a known root (an outlay plus
the level annuity payment that amortizes it at rate `r`, so `irr` must return
`r`), and the amortization invariants (level payment, `principal = payment −
interest`, payments summing to `pv + Σ interest`, final balance `~0`). **All**
real comparisons go through a tolerance helper — the suite never compares
stringified reals, since real formatting differs across MLton and Poly/ML.

## Example

`make example` prints PV/FV of a single sum, the NPV and IRR of a project
stream, and the full amortization schedule of a loan (output is byte-identical
under MLton and Poly/ML):

```
=== sml-tvm demo ==============================================

Single sum (rate = 5% per period)
  fv of 1000 in 10 periods = 1628.89
  pv of 1000 due in 10     = 613.91

Project cash flows (t = 0,1,2,3,4)
  flows           = [-1000, 300, 400, 500, 600]
  NPV @ 10%       = 388.77
  IRR             = 24.89%

Loan: 10000 over 12 periods @ 5% per period
  level payment   = 1128.25
  amortization schedule:
  period  1: pay 1128.25  int 500.00  prin 628.25  bal 9371.75
  period  2: pay 1128.25  int 468.59  prin 659.67  bal 8712.08
  period  3: pay 1128.25  int 435.60  prin 692.65  bal 8019.43
  period  4: pay 1128.25  int 400.97  prin 727.28  bal 7292.15
  period  5: pay 1128.25  int 364.61  prin 763.65  bal 6528.50
  period  6: pay 1128.25  int 326.42  prin 801.83  bal 5726.67
  period  7: pay 1128.25  int 286.33  prin 841.92  bal 4884.75
  period  8: pay 1128.25  int 244.24  prin 884.02  bal 4000.73
  period  9: pay 1128.25  int 200.04  prin 928.22  bal 3072.52
  period 10: pay 1128.25  int 153.63  prin 974.63  bal 2097.89
  period 11: pay 1128.25  int 104.89  prin 1023.36  bal 1074.53
  period 12: pay 1128.25  int 53.73  prin 1074.53  bal 0.00

===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator can crash on some inputs. See
`.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).
