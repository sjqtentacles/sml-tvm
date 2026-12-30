(* tvm.sig

   Time value of money (TVM): the core financial-math identities for moving a
   single sum or a level cash stream through time at a periodic interest rate,
   plus the two analyses that fall out of them -- net present value (NPV),
   internal rate of return (IRR), the level amortizing payment (PMT), and the
   period-by-period amortization schedule.

   Everything is built on Basis-library `real`/`int` values threaded through
   pure helpers. There is no FFI, no wall-clock, no ambient randomness, and no
   threads, and every iterative routine (IRR) runs a *fixed* number of
   bisection steps against a *fixed* tolerance, so the same inputs produce
   byte-identical results under MLton and Poly/ML.

   Conventions:
     - `rate` is the periodic rate as a decimal (0.05 = 5% per period), not a
       percentage. `n` is a count of whole periods.
     - Sign convention: `pv`/`fv`/`npv` return the value as a *positive* number
       for a positive future/present amount; `pmt` returns a positive payment
       for a positive present value (the amount to pay each period to retire a
       loan of `pv`). Callers who prefer the cash-flow sign convention can
       negate as needed.
     - Discounting uses the standard compound factor `(1 + rate)^n`. A zero
       rate degrades gracefully to the undiscounted forms (`pv = fv`,
       `pmt = pv / n`).
     - `npv rate cfs` treats `cfs` as cash flows at times `t = 0, 1, 2, ...`;
       the `t = 0` flow is undiscounted, matching the textbook/spreadsheet
       `NPV(rate, cf0, cf1, ...)` convention where `cf0` is the initial flow.
     - `irr cfs` finds the rate making `npv rate cfs = 0`. It returns `NONE`
       when the stream has no sign change (so no root can be bracketed) or no
       root is found within the search range; otherwise `SOME r`.
     - A `rate` that is not finite, or is exactly -1 (-100%), raises `Domain`.
       The one exception is `fv` at -1 with `n >= 0`, a total loss. *)

signature TVM =
sig
  (* Present value of a single future sum `fv`, `n` periods out, at periodic
     `rate`:  pv = fv / (1 + rate)^n. *)
  val pv : { rate : real, n : int, fv : real } -> real

  (* Future value of a single present sum `pv`, `n` periods out, at periodic
     `rate`:  fv = pv * (1 + rate)^n. *)
  val fv : { rate : real, n : int, pv : real } -> real

  (* Net present value of `cfs` (cash flows at t = 0, 1, 2, ...) at periodic
     `rate`. The t = 0 flow is not discounted. The empty stream has NPV 0. *)
  val npv : real -> real list -> real

  (* Internal rate of return: the `r` with `npv r cfs = 0`, found by bracketing
     a sign change and bisecting a fixed number of steps. Returns `NONE` when no
     sign change can be bracketed in the search range or no root is found. *)
  val irr : real list -> real option

  (* Level payment that amortizes a present value `pv` over `n` periods at
     periodic `rate`:  pmt = pv * rate / (1 - (1 + rate)^-n), degrading to
     `pv / n` when `rate = 0`. Raises `Domain` if `n <= 0`, or if the annuity
     factor is 0 (`rate = -2` with `n` even). *)
  val pmt : { rate : real, n : int, pv : real } -> real

  (* The amortization schedule for a loan of `pv` over `n` periods at periodic
     `rate`: one record per period (1..n), each giving the level `payment`, the
     `interest` portion (balance * rate), the `principal` repaid
     (payment - interest), and the remaining `balance` after the payment. The
     final `balance` is ~0 by construction. Empty when `n = 0`; raises `Domain`
     if `n < 0`. *)
  val amortization :
    { rate : real, n : int, pv : real }
    -> { payment : real, interest : real, principal : real, balance : real } list
end
