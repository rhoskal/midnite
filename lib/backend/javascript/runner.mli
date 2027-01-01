(** Generate Node.js launchers and workers. The ordinary ES modules from
    {!Codegen} contain neither command-line policy nor a test harness. *)

open Common
open Semantics

type runnable = private {
  launcher : string;  (** The module Node.js starts. *)
  worker : string;  (** The module it runs on a worker thread. *)
  files : (string * string) list;
      (** Relative paths and sources of all imports, including the entry. *)
  listens : bool;
      (** A command using [Http.Server.Listen]. Keep a host channel open even
          without grants, and forward termination requests to drain listeners.
      *)
}
(** A complete set of ES modules to run as
    [node launcher worker channel args...]. The channel is a descriptor for host
    requests, or [-1] without a host. Only the remaining arguments reach
    [Cli.arguments]. The launcher reports runtime failures as a one-line message
    and a non-zero exit code. *)

val stack_megabytes : int
(** How much stack the launcher gives the worker. Node.js gives its main thread
    about one megabyte. *)

val application_failure : int
(** The launcher's status for a [Cli.Failure], internal to [midnite run]. Its
    message has already gone to standard error; the command exits with 1. *)

val provided : (string * string list) list
(** The effect groups [midnite run] can answer, each under its full name with
    its operations in slot order. A [foreign effect] has no operations. *)

val generate_run : Checked.program -> (runnable, Diagnostics.t) result
(** Compile a program checked with [~runs:true], including source positions for
    arithmetic failures and any extra standard modules the worker needs. The
    worker shares no scope with the program, which is free to define [console]
    or [process].

    For an action the worker calls [Cli.run] once, providing an outermost
    handler for the required groups. A group the host cannot supply is an error
    before execution. File and environment operations use the channel or report
    denial in the operation's error type without one. For an action with
    requirements, drive the root job and its children on the host event loop and
    join them before reporting the exit.

    A [main] that is a [String] is printed as the text it is. Any other value is
    printed the way the entry would write it, such as [Some(Shape.Circle(1.0))]
    or [["a", "b"]]: a [String] inside it has its quotes and escapes, a [Char]
    has them wherever it is, [Dec] and [Float] use their [to_string] functions,
    and a function is printed as [<function>]. A [Bytes] value shows its length
    and a short hexadecimal preview. A value of a type whose constructors the
    entry cannot name is printed all the same, with the module of each
    constructor in front of it. *)

type checks = {
  runner : string;  (** The ES module running the cases. *)
  modules : (string * string) list;
      (** The paths and sources of all modules needed by this batch. *)
}
(** A batch of tests or documentation examples. The runner writes one
    newline-terminated record per case, in order, with tab-separated fields: its
    number from zero, then [pass], [stopped] and a runtime error, or a failure
    as described below. A missing record is a runner error, not a pass. A
    [different] record includes two values and optionally the path to the
    differing parts shown. Values use the client's spelling, with opaque types
    shown by name only. *)

val generate_tests : Checked.program -> Checked.test list -> checks
(** Call the selected tests of the entry once each, in order. A failed check
    reports [fail] and a quoted message (shortened if necessary) or [different]
    and the actual and expected values. *)

val generate_examples : Checked.program -> Checked.examples list -> checks
(** Run the checked documentation examples of each module in order. A failed
    example reports [false] or, for a top-level [==], [different] and the left
    and right values. Evaluate the operands once, in order, and compare them
    with the same equality as the program. *)

val sequence : checks list -> runnable
(** Run independent batches in one Node.js process, freeing the worker's module
    cache between batches as needed. Each runner imports its own copies of its
    modules. There are no command-line inputs or grants.

    Each report starts with [batch], a tab and the batch number from zero, then
    the case records with their own numbering from zero. An empty line ends each
    report. A failure loading a batch stops the sequence before that line or any
    subsequent batch. *)
