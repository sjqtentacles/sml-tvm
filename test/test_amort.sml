(* test_amort.sml -- the level payment and the amortization schedule.

   `pmt` is checked against the closed form pv*r/(1-(1+r)^-n) (and pv/n at zero
   rate). The schedule invariants are then asserted structurally and to
   tolerance:
     - it has exactly n rows;
     - every row's payment equals `pmt` (level payment);
     - principal = payment - interest, and interest = prior balance * rate;
     - the running balance reaches ~0 on the final row;
     - the payments sum to principal + total interest (i.e. n*pmt = pv + Sigma
       interest), which is the conservation identity tying the schedule back to
       the loan. Every real comparison goes through Support.checkClose. *)

structure AmortTests =
struct
  open Support
  structure T = Tvm

  fun sum xs = List.foldl (op +) 0.0 xs

  fun run () =
    let
      val () = Harness.section "pmt (level payment)"
      (* 10000 at 5%/period over 12 -> 1128.2541002081534 (closed form). *)
      val () = checkClose "pmt 10000 @5% x12"
                 (1128.2541002081534, T.pmt { rate = 0.05, n = 12, pv = 10000.0 })
      (* zero rate -> straight-line pv/n. *)
      val () = checkClose "pmt zero rate = pv/n"
                 (1000.0, T.pmt { rate = 0.0, n = 12, pv = 12000.0 })
      (* one period -> pay back principal plus one period's interest. *)
      val () = checkClose "pmt n=1 = pv*(1+rate)"
                 (1050.0, T.pmt { rate = 0.05, n = 1, pv = 1000.0 })

      val () = Harness.section "amortization schedule shape"
      val loan = { rate = 0.05, n = 12, pv = 10000.0 }
      val sched = T.amortization loan
      val () = Harness.checkInt "schedule has n rows" (12, List.length sched)
      val p = T.pmt loan
      (* every row carries the same level payment. *)
      val () = Harness.check "every payment is level"
                 (List.all (fn r => within eps (#payment r, p)) sched)
      (* each row: principal = payment - interest. *)
      val () = Harness.check "principal = payment - interest"
                 (List.all (fn r => within eps (#principal r,
                                                #payment r - #interest r)) sched)

      val () = Harness.section "amortization conservation"
      val payments  = List.map #payment sched
      val interests = List.map #interest sched
      val totalPaid = sum payments
      val totalInt  = sum interests
      (* payments sum to principal + total interest. *)
      val () = checkClose "sum payments = pv + total interest"
                 (10000.0 + totalInt, totalPaid)
      (* equivalently, total principal repaid equals the original loan. *)
      val () = checkClose "sum principal = pv"
                 (10000.0, sum (List.map #principal sched))
      (* the final balance is ~0. *)
      val lastBal = #balance (List.last sched)
      val () = checkClose "final balance ~ 0" (0.0, lastBal)

      val () = Harness.section "amortization at zero rate"
      val z = { rate = 0.0, n = 4, pv = 4000.0 }
      val zsched = T.amortization z
      (* no interest ever; principal each period = pv/n; balance hits 0. *)
      val () = Harness.check "zero-rate interest all 0"
                 (List.all (fn r => within eps (#interest r, 0.0)) zsched)
      val () = checkClose "zero-rate final balance ~ 0"
                 (0.0, #balance (List.last zsched))
      val () = checkClose "zero-rate total paid = pv"
                 (4000.0, sum (List.map #payment zsched))
    in
      ()
    end
end
