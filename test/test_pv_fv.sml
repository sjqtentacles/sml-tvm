(* test_pv_fv.sml -- present value, future value, and their round-trip identity.

   All expected figures are textbook closed forms computed independently:
     pv  = fv / (1 + r)^n
     fv  = pv * (1 + r)^n
   so `pv` and `fv` must invert one another exactly (up to round-off), and a
   zero rate must collapse both to the identity. Every comparison goes through
   Support.checkClose -- never a stringified real. *)

structure PvFvTests =
struct
  open Support
  structure T = Tvm

  fun run () =
    let
      val () = Harness.section "future value (single sum)"
      (* 1000 at 5%/period for 10 periods -> 1000 * 1.05^10 = 1628.894626777... *)
      val () = checkClose "fv 1000 @5% x10"
                 (1628.894626777442, T.fv { rate = 0.05, n = 10, pv = 1000.0 })
      (* 1000 at 10%/period for 1 period -> 1100. *)
      val () = checkClose "fv 1000 @10% x1"
                 (1100.0, T.fv { rate = 0.10, n = 1, pv = 1000.0 })
      (* zero rate -> unchanged. *)
      val () = checkClose "fv zero rate = pv"
                 (1000.0, T.fv { rate = 0.0, n = 25, pv = 1000.0 })
      (* zero periods -> unchanged. *)
      val () = checkClose "fv n=0 = pv"
                 (1000.0, T.fv { rate = 0.07, n = 0, pv = 1000.0 })

      val () = Harness.section "present value (single sum)"
      (* 1000 due in 10 periods at 5% -> 1000 / 1.05^10 = 613.913253537... *)
      val () = checkClose "pv 1000 @5% x10"
                 (613.9132535407591, T.pv { rate = 0.05, n = 10, fv = 1000.0 })
      (* 1100 due in 1 period at 10% -> 1000. *)
      val () = checkClose "pv 1100 @10% x1"
                 (1000.0, T.pv { rate = 0.10, n = 1, fv = 1100.0 })
      val () = checkClose "pv zero rate = fv"
                 (1000.0, T.pv { rate = 0.0, n = 25, fv = 1000.0 })
      val () = checkClose "pv n=0 = fv"
                 (1000.0, T.pv { rate = 0.07, n = 0, fv = 1000.0 })

      val () = Harness.section "pv and fv are inverses"
      (* fv (pv x) = x and pv (fv x) = x for several (rate, n). *)
      val () = checkClose "fv o pv = id"
                 (1000.0,
                  T.fv { rate = 0.08, n = 7,
                         pv = T.pv { rate = 0.08, n = 7, fv = 1000.0 } })
      val () = checkClose "pv o fv = id"
                 (2500.0,
                  T.pv { rate = 0.03, n = 15,
                         fv = T.fv { rate = 0.03, n = 15, pv = 2500.0 } })
      (* a higher rate discounts a fixed future sum to a smaller present value. *)
      val () = Harness.check "higher rate -> smaller pv"
                 (T.pv { rate = 0.10, n = 5, fv = 1000.0 }
                  < T.pv { rate = 0.05, n = 5, fv = 1000.0 })

      val () = Harness.section "pv and fv at rates of -100% and below"
      val () = checkDomain "pv rate = -1" (fn () => T.pv { rate = ~1.0, n = 2, fv = 1.0 })
      val () = checkClose "pv rate < -1 follows the formula" (0.25, T.pv { rate = ~3.0, n = 2, fv = 1.0 })
      val () = checkDomain "pv rate infinite"
                 (fn () => T.pv { rate = Real.posInf, n = 2, fv = 1.0 })
      val () = checkClose "fv rate < -1: losing 150% leaves a debt"
                 (~50.0, T.fv { rate = ~1.5, n = 1, pv = 100.0 })
      val () = checkDomain "fv rate = -1, n < 0"
                 (fn () => T.fv { rate = ~1.0, n = ~1, pv = 1.0 })
      val () = checkClose "fv rate = -1 is a total loss"
                 (0.0, T.fv { rate = ~1.0, n = 2, pv = 1000.0 })
      val () = checkClose "pv rate just above -1"
                 (4.0, T.pv { rate = ~0.5, n = 2, fv = 1.0 })
    in
      ()
    end
end
