(* Typed effects shared by source extraction and symbolic verification. This is
   a supplied logical-prefix protocol; native importers must establish the
   correspondence between committed groups and these generations. *)
type footprint = { resource : string; offset : Exp.nexp; bytes : int }

(* Complete entails every named milestone. Distinct milestones do not entail
   one another; only Complete can discharge the operation's final drain. *)
type completion = Complete | Milestone of string
type lifetime = Instant | Until of completion

type memory_effect = {
  footprint : footprint;
  write : bool;
  lifetime : lifetime;
}

type operation =
  | Issue of footprint * footprint
  | Await of string * Exp.nexp
  (* Internal lowering of restricted contracts, not v1 supplied-model syntax. *)
  | Grouped_issue of { effects : memory_effect list; async_proxy : bool }
  | Commit_group
  | Wait_group of int * completion
  | Proxy_fence
  | Read of footprint
  | Write of footprint
  | Barrier

type event = {
  id : string;
  iterations : Exp.nexp;
  guard : Exp.bexp;
  time : Exp.nexp;
  operation : operation;
}

type resource = { name : string; shared : bool; extent : Exp.nexp }

(* A model of every CTA of a launch. [index] names the parameters that
   identify the CTA; [instance] the parameters that take their own value in
   each CTA (the index, loaded values, loop counters and values derived from
   them); every other parameter is launch-wide. [pair_assumptions] relate one
   CTA's instance parameters to another CTA's, which are written with the
   suffix __cta2. *)
type grid = {
  index : string list;
  instance : string list;
  pair_assumptions : Exp.bexp list;
}

type request = {
  parameters : (string * int * int) list;
  (* Relations among parameters that a supplied model assumes, as part of its
     parameter domain (for example a buffer at least as long as the rows a
     launch touches). Empty for every earlier model. *)
  assumptions : Exp.bexp list;
  (* Opt-in: products of variables and division by a positive parameter, only
     in footprints, extents and assumptions. Guards, times and iteration counts
     stay linear because they sit under the nested ordering quantifiers. *)
  nonlinear : bool;
  (* Opt-in: check that two different CTAs never access overlapping global
     bytes when one of them writes. None for every earlier model. *)
  grid : grid option;
  actors : int;
  resources : resource list;
  events : event list;
  exit_time : Exp.nexp;
  timeout_ms : int;
}
