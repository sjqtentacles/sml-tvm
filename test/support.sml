(* support.sml -- shared helpers for the sml-tvm tests.

   Every quantity this library computes is a `real`, and real formatting differs
   across MLton and Poly/ML, so NOTHING here ever compares stringified reals.
   Instead `Support.checkClose` (and the list form `checkCloseList`) decide
   equality with an absolute tolerance and report on the harness's structural
   `check`. The default tolerance `eps = 1e~9` is comfortably tighter than any
   textbook figure we assert and far looser than the deterministic round-off the
   two compilers share, so the suite is byte-stable across both.

   The helpers also bundle a couple of fixed cash-flow streams reused by several
   suites, keeping the per-suite files focused on the assertions. *)

structure Support =
struct
  structure T = Tvm

  val eps = 1e~9

  fun within tol (a, b) = Real.abs (a - b) <= tol

  (* `checkClose name (expected, actual)`: pass iff |expected - actual| <= eps.
     The failure detail prints both values via Real.toString purely for the
     human reading a failure -- it is never used to decide pass/fail. *)
  fun checkCloseTol tol name (expected, actual) =
    if within tol (expected, actual)
    then Harness.check name true
    else ( Harness.check name false
         ; print ("       expected " ^ Real.toString expected
                  ^ " got " ^ Real.toString actual ^ "\n") )

  fun checkClose name pair = checkCloseTol eps name pair

  (* `checkDomain name thunk`: pass iff the thunk raises Domain. *)
  fun checkDomain name thunk =
    Harness.check name ((ignore (thunk ()); false) handle Domain => true)

  (* List form: same length and each element within eps. *)
  fun checkCloseList name (expected, actual) =
    let
      fun go ([], []) = true
        | go (x :: xs, y :: ys) = within eps (x, y) andalso go (xs, ys)
        | go _ = false
    in
      Harness.check name (go (expected, actual))
    end

  (* A classic textbook stream: invest 1000 today, receive these inflows over
     the next four years. Used by the NPV suite. *)
  val stream1000 = [~1000.0, 300.0, 400.0, 500.0, 600.0]

  (* Build a cash-flow stream with a *known* IRR: an outlay of `c0` followed by
     `n` equal inflows of `pmt`, where `pmt` is the level payment that
     amortizes `~c0` at rate `r`. Then `irr` of the stream must recover `r`. *)
  fun annuityStream { rate, n, outlay } =
    let val p = Tvm.pmt { rate = rate, n = n, pv = ~outlay }
    in outlay :: List.tabulate (n, fn _ => p) end
end
