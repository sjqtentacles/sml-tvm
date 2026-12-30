(* tvm.sml -- time-value-of-money core, pure Standard ML.

   The single-sum identities (`pv`, `fv`) are direct closed forms; the level
   payment divides by an annuity factor summed term by term. `npv` folds the cash-flow list discounting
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

  (* At a rate of exactly -100% the compound factor is zero and cannot be
     divided by. *)
  fun checkRate rate =
    if Real.isFinite rate andalso Real.!= (rate, ~1.0) then () else raise Domain

  (* Compounding forward at exactly -100% is a total loss, not an error. *)
  fun fv { rate, n, pv } =
    (if n >= 0 andalso Real.== (rate, ~1.0) then () else checkRate rate;
     pv * factor (rate, n))

  fun pv { rate, n, fv } = (checkRate rate; fv / factor (rate, n))

  (* NPV with the t=0 flow undiscounted: c0 + c1/(1+r) + c2/(1+r)^2 + ... *)
  fun npv rate cfs =
    let
      val () = checkRate rate
      val base = 1.0 + rate
      fun go (_, []) = 0.0
        | go (disc, c :: rest) = c / disc + go (disc * base, rest)
    in
      go (1.0, cfs)
    end

  (* Level payment amortizing pv over n periods at periodic rate: pv divided by
     the annuity factor (1+rate)^-1 + ... + (1+rate)^-n. That sum equals
     (1 - (1+rate)^-n) / rate, but adding it up term by term does not cancel
     when rate is tiny, and it is exactly n when rate = 0. It is zero when rate
     = -2 and n is even; no payment amortizes such a loan. *)
  fun pmt { rate, n, pv } =
    let
      val () = checkRate rate
      val () = if n <= 0 then raise Domain else ()
      val v = 1.0 / (1.0 + rate)
      fun annuity (0, acc) = acc
        | annuity (k, acc) = annuity (k - 1, (acc + 1.0) * v)
      val total = annuity (n, 0.0)
    in
      if Real.== (total, 0.0) then raise Domain else pv / total
    end

  (* Amortization schedule: n rows, each with the level payment, the interest
     on the opening balance, the principal repaid, and the closing balance.
     A loan over 0 periods has no rows. *)
  fun amortization { rate, n, pv } =
    let
      val () = checkRate rate
      val payment = if n = 0 then 0.0 else pmt { rate = rate, n = n, pv = pv }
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
     byte-identical across compilers.

     Two roots can share one grid cell, where the NPV has the same sign at both
     ends. Its slope then points towards zero at both ends, so such a cell holds
     a turning point; if the NPV has crossed zero there, the lower root lies
     between the left end and that point.

     Close to -100% the discount factor of a late flow underflows and the NPV
     is infinite or NaN; those grid points say nothing about a sign and are
     skipped, and the scan starts from the lowest rate with a finite NPV.
     Leading zero flows only add to that and move no root, so they are dropped.
     A stream with no root found over the grid yields NONE. *)
  val rLow   = ~0.9999      (* just above -100%: (1+r) stays positive *)
  val rHigh  = 10.0         (* 1000% per period upper search bound      *)
  val gridN  = 2000         (* number of grid intervals                 *)
  val bisectSteps = 200     (* bisection iterations (fixed)             *)

  (* Derivative of NPV in the rate: the sum of -t * c_t / (1+r)^(t+1). *)
  fun npvSlope rate cfs =
    let
      val base = 1.0 + rate
      fun go (_, _, []) = 0.0
        | go (t, disc, c :: rest) = ~t * c / disc + go (t + 1.0, disc * base, rest)
    in
      go (0.0, base, cfs)
    end

  fun irr cfs =
    (* flows that never change sign have no root (all-zero ones, every rate) *)
    if not (List.exists (fn c => c > 0.0) cfs andalso
            List.exists (fn c => c < 0.0) cfs)
    then NONE
    else
        let
          val step = (rHigh - rLow) / Real.fromInt gridN

          fun dropZeros (l as c :: rest) = if Real.== (c, 0.0) then dropZeros rest else l
            | dropZeros [] = []
          val cfs = dropZeros cfs

          fun f r = npv r cfs
          fun slope r = npvSlope r cfs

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

          (* Look for a turning point in [a,b], where the slope is da at a and
             has the other sign at b, stopping at the first point where the NPV
             is zero or no longer has the sign of fa. *)
          fun crossing (a, fa, da, b, k) =
            if k = 0 then NONE
            else
              let
                val m  = (a + b) / 2.0
                val fm = f m
              in
                if Real.== (fm, 0.0) orelse (fa < 0.0) <> (fm < 0.0)
                then SOME (m, fm)
                else if (da < 0.0) = (slope m < 0.0)
                then crossing (m, fa, da, b, k - 1)
                else crossing (a, fa, da, m, k - 1)
              end

          fun turnsBack (fa, da, db) =
            if fa < 0.0 then da > 0.0 andalso db < 0.0
            else da < 0.0 andalso db > 0.0

          (* The lowest rate in [a,b] whose NPV is finite, given that it is at
             b and not at a. *)
          fun firstFinite (a, b, 0) = b
            | firstFinite (a, b, k) =
                let val m = (a + b) / 2.0
                in
                  if Real.isFinite (f m) then firstFinite (a, m, k - 1)
                  else firstFinite (m, b, k - 1)
                end

          (* Walk the grid from rLow, looking for the first root. `prev` is the
             grid point before this one, if its NPV was finite. *)
          fun scan (i, prev) =
            if i > gridN then NONE
            else
              let
                val r  = rLow + step * Real.fromInt i
                val fr = f r
              in
                if not (Real.isFinite fr) then scan (i + 1, NONE)
                else if Real.== (fr, 0.0) then SOME r
                else
                  let
                    val dr = slope r
                    fun next () = scan (i + 1, SOME (r, fr, dr))
                  in
                    case (case prev of
                              SOME p => SOME p
                            | NONE =>
                                if i = 0 then NONE
                                else
                                  let val a = firstFinite (r - step, r, bisectSteps)
                                  in SOME (a, f a, slope a) end) of
                        NONE => next ()
                      | SOME (a, fa, da) =>
                          if (fa < 0.0) <> (fr < 0.0)
                          then SOME (bisect (a, fa, r, fr, bisectSteps))
                          else if turnsBack (fa, da, dr)
                          then
                            case crossing (a, fa, da, r, bisectSteps) of
                                NONE => next ()
                              | SOME (m, fm) =>
                                  if Real.== (fm, 0.0) then SOME m
                                  else SOME (bisect (a, fa, m, fm, bisectSteps))
                          else next ()
                  end
              end
        in
          scan (0, NONE)
        end
end
