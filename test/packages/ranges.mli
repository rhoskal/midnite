(** What can one finite, complete survey say about a dependency promise? This is
    a read-only trial, not a rule for accepting or selecting releases. *)

type claim =
  | Builds  (** The release checks in each permitted graph. *)
  | Keeps_api  (** It also preserves the checked surface at acceptance. *)

type switch = {
  requester : Scope.id * Selection.version;
  request : Selection.requirement;
  working : Selection.version;
  failing : Selection.version;
}
(** An unchanged release selected different pins on this edge. Evidence for the
    owner to investigate, not proof of the unique cause. *)

type suggestion =
  | Narrow of Selection.requirement list
      (** Each alternative excludes this witness while retaining every graph not
          known to refute the claim. Not necessarily a unique cause or a fix for
          other witnesses. Recheck any proposed release. *)
  | Transitive of switch list
      (** Working graphs have the same direct pins. Inspect these indirect
          requests instead of changing a requirement on the root. *)
  | Interior of Scope.id  (** A failing version lies between working ones. *)
  | Combination  (** Each direct pin also works in a different combination. *)

type verdict =
  | Refuted of (Acceptance.sample * suggestion) list
  | Review of Acceptance.sample list
  | No_counterexample

val assess : claim -> Acceptance.survey -> verdict
(** A located compiler failure refutes both claims. A checked breaking change
    also refutes [Keeps_api]; other surface differences warrant review. Even
    [No_counterexample] covers only the observed catalogue and environment, not
    behaviour or future releases. *)
