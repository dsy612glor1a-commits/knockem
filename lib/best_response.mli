(* lib/best_response.mli *)

(** Independent exact Best-Response tree evaluator and Nash exploitability oracle. *)

type report = {
  ev_p0 : float;
  br_ev_p0 : float;
  br_ev_p1 : float;
  nash_conv : float;
  exploitability_chips : float;
  exploitability_mbb : float;
}

val evaluate_ev_p0_with_ws :
  ?kernel:Terminal.kernel ->
  Arena.t ->
  Arena.workspace ->
  strategy:Float.Array.t ->
  float

val evaluate_ev_p0 :
  ?kernel:Terminal.kernel ->
  Arena.t ->
  strategy:Float.Array.t ->
  float

val compute_with_ws :
  ?kernel:Terminal.kernel ->
  Arena.t ->
  Arena.workspace ->
  strategy:Float.Array.t ->
  report

val compute :
  ?kernel:Terminal.kernel ->
  Arena.t ->
  strategy:Float.Array.t ->
  report
