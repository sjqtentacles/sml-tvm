(* test_npv_irr.sml -- net present value and internal rate of return.

   NPV expected figures are hand-computed by discounting each flow
   independently (c_t / (1+r)^t, t = 0,1,2,...); the t=0 flow is undiscounted.
   IRR is exercised on streams *constructed* to have a known root: an outlay
   followed by the level annuity payment that amortizes it at rate r, whose
   IRR must recover r. Streams with no sign change must yield NONE. Every real
   comparison goes through Support.checkClose. *)

structure NpvIrrTests =
struct
  open Support
  structure T = Tvm

  fun valOrNaN NONE = 1.0e300   (* sentinel that no tolerance check will match *)
    | valOrNaN (SOME r) = r

  fun run () =
    let
      val () = Harness.section "npv"
      (* hand-computed: -1000 + 300/1.1 + 400/1.21 + 500/1.331 + 600/1.4641 *)
      val () = checkClose "npv 10% of textbook stream"
                 (388.771258793798, T.npv 0.10 stream1000)
      (* at rate 0, NPV is just the undiscounted sum. *)
      val () = checkClose "npv 0% = sum of flows"
                 (800.0, T.npv 0.0 stream1000)
      (* empty stream -> 0. *)
      val () = checkClose "npv of [] = 0" (0.0, T.npv 0.10 [])
      (* a single t=0 flow is never discounted, regardless of rate. *)
      val () = checkClose "npv of single flow = flow"
                 (500.0, T.npv 0.25 [500.0])
      (* NPV is decreasing in the discount rate for a conventional stream. *)
      val () = Harness.check "npv decreasing in rate"
                 (T.npv 0.20 stream1000 < T.npv 0.05 stream1000)

      val () = Harness.section "irr recovers a constructed rate"
      (* outlay 1000, four level payments amortizing it at 8% -> IRR = 8%. *)
      val s8 = annuityStream { rate = 0.08, n = 4, outlay = ~1000.0 }
      val () = checkCloseTol 1e~6 "irr of 8% annuity = 0.08"
                 (0.08, valOrNaN (T.irr s8))
      (* same construction at 3% over 10 periods. *)
      val s3 = annuityStream { rate = 0.03, n = 10, outlay = ~5000.0 }
      val () = checkCloseTol 1e~6 "irr of 3% annuity = 0.03"
                 (0.03, valOrNaN (T.irr s3))
      (* the textbook stream's IRR makes its own NPV vanish. *)
      val () =
        case T.irr stream1000 of
            NONE => Harness.check "irr stream1000 found" false
          | SOME r => checkCloseTol 1e~6 "npv at irr(stream1000) ~ 0"
                        (0.0, T.npv r stream1000)

      val () = Harness.section "irr returns NONE without a sign change"
      (* all-positive flows: NPV is positive at every rate, no root. *)
      val () = Harness.check "irr all-positive = NONE"
                 (not (Option.isSome (T.irr [100.0, 200.0, 300.0])))
      (* all-negative flows likewise. *)
      val () = Harness.check "irr all-negative = NONE"
                 (not (Option.isSome (T.irr [~100.0, ~200.0, ~300.0])))
      (* empty / singleton streams cannot bracket a root. *)
      val () = Harness.check "irr [] = NONE" (not (Option.isSome (T.irr [])))
      val () = Harness.check "irr singleton = NONE"
                 (not (Option.isSome (T.irr [~100.0])))
      (* every rate is a root of a zero stream, so none is its IRR. *)
      val () = Harness.check "irr all-zero = NONE" (not (Option.isSome (T.irr [0.0, 0.0])))
      val () = Harness.check "irr zeros and positives = NONE"
                 (not (Option.isSome (T.irr [0.0, 0.0, 5.0])))

      val () = Harness.section "irr of long streams"
      (* 1000 grows to 2000 over 119 periods: 2^(1/119) - 1. The discount factor
         underflows at the lowest grid rates, where 0/0 is not a sign change. *)
      val () = checkCloseTol 1e~9 "irr skips rates where npv is not finite"
                 (Math.exp (Math.ln 2.0 / 119.0) - 1.0,
                  valOrNaN (T.irr (1000.0 :: List.tabulate (118, fn _ => 0.0) @ [~2000.0])))

      (* -1000 then 30 is a rate of -97%, however many empty periods come first *)
      fun zeros n = List.tabulate (n, fn _ => 0.0)
      val () = checkCloseTol 1e~9 "irr after 200 empty periods"
                 (~0.97, valOrNaN (T.irr (zeros 200 @ [~1000.0, 30.0])))
      val () = checkCloseTol 1e~9 "irr after 1000 empty periods"
                 (~0.97, valOrNaN (T.irr (zeros 1000 @ [~1000.0, 30.0])))
      (* the root shares a grid cell with rates where npv is not finite *)
      val () = checkCloseTol 1e~9 "irr next to rates where npv is not finite"
                 (~0.997, valOrNaN (T.irr (~1.0 :: zeros 76 @ [~1000.0, 3.0])))

      val () = Harness.section "irr with two roots close together"
      (* -(x - 1.101)(x - 1.104) with x = 1 + r, both inside one grid cell. *)
      val () = checkCloseTol 1e~9 "lower of two roots in one grid cell"
                 (0.101, valOrNaN (T.irr [~1.0, 2.205, ~1.215504]))
      val () = checkCloseTol 1e~9 "same with the signs flipped"
                 (0.101, valOrNaN (T.irr [1.0, ~2.205, 1.215504]))
      (* -((x - 1.1)^2 + 1e-6) turns back without reaching zero. *)
      val () = Harness.check "a near miss is not a root"
                 (not (Option.isSome (T.irr [~1.0, 2.2, ~1.210001])))
      (* roots 0.1 and 0.5 lie in different cells. *)
      val () = checkCloseTol 1e~9 "lowest of two separated roots"
                 (0.1, valOrNaN (T.irr [~1.0, 2.6, ~1.65]))

      val () = Harness.section "npv at rates of -100% and below"
      val () = checkDomain "npv rate = -1" (fn () => T.npv ~1.0 [1.0, 2.0])
      val () = checkClose "npv rate < -1 follows the formula" (~3.0, T.npv ~1.5 [1.0, 2.0])
      val () = checkDomain "npv rate infinite" (fn () => T.npv Real.posInf [1.0, 2.0])
      val () = checkClose "npv just above -1" (5.0, T.npv ~0.5 [1.0, 2.0])
    in
      ()
    end
end
