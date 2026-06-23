(* demo.sml

   A tour of `sml-tvm`: present/future value of a single sum, the NPV and IRR
   of a project cash-flow stream, the level payment on a loan, and the first
   few rows (plus the final row) of its amortization schedule. Output is
   deterministic and byte-identical across MLton and Poly/ML -- no clocks, no
   randomness.

   Build and run with `make example`. *)

structure T = Tvm

fun line s = print (s ^ "\n")

(* Fixed-width-ish money formatting without locale or clock dependence:
   round to 2 decimals via truncation of (x*100 + 0.5). *)
fun money x =
  let
    val neg = x < 0.0
    val a = Real.abs x
    val cents = Real.floor (a * 100.0 + 0.5)
    val whole = cents div 100
    val freal = cents mod 100
    val frac = (if freal < 10 then "0" else "") ^ Int.toString freal
  in
    (if neg then "-" else "") ^ Int.toString whole ^ "." ^ frac
  end

fun pct r = money (r * 100.0) ^ "%"

val () = line "=== sml-tvm demo =============================================="
val () = line ""

val () = line "Single sum (rate = 5% per period)"
val () = line ("  fv of 1000 in 10 periods = " ^ money (T.fv { rate = 0.05, n = 10, pv = 1000.0 }))
val () = line ("  pv of 1000 due in 10     = " ^ money (T.pv { rate = 0.05, n = 10, fv = 1000.0 }))
val () = line ""

val project = [~1000.0, 300.0, 400.0, 500.0, 600.0]
val () = line "Project cash flows (t = 0,1,2,3,4)"
val () = line ("  flows           = [-1000, 300, 400, 500, 600]")
val () = line ("  NPV @ 10%       = " ^ money (T.npv 0.10 project))
val () = line ("  IRR             = "
               ^ (case T.irr project of
                      NONE => "none"
                    | SOME r => pct r))
val () = line ""

val loan = { rate = 0.05, n = 12, pv = 10000.0 }
val () = line "Loan: 10000 over 12 periods @ 5% per period"
val () = line ("  level payment   = " ^ money (T.pmt loan))

val sched = T.amortization loan

fun showRow (i, r : { payment:real, interest:real, principal:real, balance:real }) =
  line ("  period " ^ (if i < 10 then " " else "") ^ Int.toString i
        ^ ": pay " ^ money (#payment r)
        ^ "  int " ^ money (#interest r)
        ^ "  prin " ^ money (#principal r)
        ^ "  bal " ^ money (#balance r))

val () = line "  amortization schedule:"
val () = List.app (fn (i, r) => showRow (i + 1, r))
           (ListPair.zip (List.tabulate (List.length sched, fn i => i), sched))
val () = line ""
val () = line "==============================================================="
