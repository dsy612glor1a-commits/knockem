type street = {
  bet_sizes : float list;
  raise_sizes : float list;
  max_raises : int;
  include_allin : bool;
  allin_snap_ratio : float;
}

val commit_eps : float
val validate_street : context:string -> street -> unit

val build :
  street:street ->
  initial_commit:float ->
  max_commit:float ->
  big_blind:float ->
  bet_prefix:string ->
  raise_prefix:string ->
  on_showdown:(commit:float -> Game_spec.node) ->
  Game_spec.node
