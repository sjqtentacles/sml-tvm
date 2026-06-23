(* tvm.sml -- time-value-of-money core, pure Standard ML.

   The single-sum identities (`pv`, `fv`) and the level-payment / schedule
   routines are direct closed forms. `npv` folds the cash-flow list discounting
   each flow by (1+rate)^t. `irr` brackets a sign change of NPV over a fixed
   rate grid and then bisects a fixed number of steps, so it converges
   identically under MLton and Poly/ML with no dependence on machine state.

   No FFI, no IO, no clock, no randomness, no threads. *)

structure Tvm :> TVM =
struct
  (* Compound factor (1 + rate)^n for an integer period count. Implemented by
     repeated multiplication so the result is identical across compilers and
     does not route through Math.pow's transcendental path for integer powers. *)
  fun factor (rate, n) =
    let
      val base = 1.0 + rate
      fun go (0, acc) = acc
        | go (k, acc) = go (k - 1, acc * base)
    in
      if n >= 0 then go (n, 1.0)
      else 1.0 / go (~n, 1.0)
    end

  fun fv { rate, n, pv } = pv * factor (rate, n)

  fun pv { rate, n, fv } = fv / factor (rate, n)

  (* NPV with the t=0 flow undiscounted: c0 + c1/(1+r) + c2/(1+r)^2 + ... *)
  fun npv rate cfs =
    let
      val base = 1.0 + rate
      fun go (_, []) = 0.0
        | go (disc, c :: rest) = c / disc + go (disc * base, rest)
    in
      go (1.0, cfs)
    end

  (* Level payment amortizing pv over n periods at periodic rate.
       rate = 0 : straight-line pv / n
       else     : pv * rate / (1 - (1+rate)^-n) *)
  fun pmt { rate, n, pv } =
    if Real.== (rate, 0.0)
    then pv / Real.fromInt n
    else pv * rate / (1.0 - factor (rate, ~n))

  (* Amortization schedule: n rows, each with the level payment, the interest
     on the opening balance, the principal repaid, and the closing balance. *)
  fun amortization { rate, n, pv } =
    let
      val payment = pmt { rate = rate, n = n, pv = pv }
      fun build (0, _) = []
        | build (k, balance) =
            let
              val interest  = balance * rate
              val principal = payment - interest
              val balance'  = balance - principal
            in
              { payment = payment, interest = interest,
                principal = principal, balance = balance' }
              :: build (k - 1, balance')
            end
    in
      build (n, pv)
    end

  (* --- IRR by bracketing + bisection ---------------------------------------

     Scan a fixed grid of rates looking for the first adjacent pair whose NPV
     values straddle zero, then bisect that bracket a fixed number of steps.
     The grid and step count are constants, so the answer is deterministic and
     byte-identical across compilers. A stream with no sign change in NPV over
     the grid yields NONE. *)
  val rLow   = ~0.9999      (* just above -100%: (1+r) stays positive *)
  val rHigh  = 10.0         (* 1000% per period upper search bound      *)
  val gridN  = 2000         (* number of grid intervals                 *)
  val bisectSteps = 200     (* bisection iterations (fixed)             *)

  fun irr cfs =
    case cfs of
        [] => NONE
      | [_] => NONE
      | _ =>
        let
          val step = (rHigh - rLow) / Real.fromInt gridN

          fun f r = npv r cfs

          (* Bisect a bracket [a,b] with fa = f a, fb = f b of opposite sign. *)
          fun bisect (a, fa, b, fb, 0) =
                (* return the midpoint of the final bracket *)
                (a + b) / 2.0
            | bisect (a, fa, b, fb, k) =
                let
                  val m  = (a + b) / 2.0
                  val fm = f m
                in
                  if Real.== (fm, 0.0) then m
                  else if (fa < 0.0) = (fm < 0.0)
                  then bisect (m, fm, b, fb, k - 1)
                  else bisect (a, fa, m, fm, k - 1)
                end

          (* Walk the grid from rLow, looking for the first sign change. *)
          fun scan (i, prevR, prevF) =
            if i > gridN then NONE
            else
              let
                val r  = rLow + step * Real.fromInt i
                val fr = f r
              in
                if Real.== (fr, 0.0) then SOME r
                else if (prevF < 0.0) <> (fr < 0.0)
                then SOME (bisect (prevR, prevF, r, fr, bisectSteps))
                else scan (i + 1, r, fr)
              end

          val f0 = f rLow
        in
          if Real.== (f0, 0.0) then SOME rLow
          else scan (1, rLow, f0)
        end
end
