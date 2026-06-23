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
    in
      ()
    end
end
