(** Non-restoring divider. See [create] for documentation. *)

open! Base
open! Hardcaml
module Architecture = Cordic.Architecture

module type Spec = sig
  val width : int
  val signedness : Signedness.t
  val architecture : Architecture.t
end

module type Divider = sig
  module type Spec = Spec

  module Architecture = Architecture

  module Make (Spec : Spec) : sig
    module I : sig
      type 'a t =
        { clock : 'a
        ; clear : 'a
        ; numerator : 'a
        ; denominator : 'a
        ; start : 'a
        }
      [@@deriving hardcaml]
    end

    module O : sig
      type 'a t =
        { quotient : 'a
        ; remainder : 'a
        ; valid : 'a
        }
      [@@deriving hardcaml]
    end

    module State : sig
      type 'a t =
        { quot : 'a
        ; rem : 'a
        ; denom : 'a
        ; valid : 'a
        ; count : 'a
        ; running : 'a
        ; quot_mask : 'a
        }
      [@@deriving hardcaml]
    end

    (** Creates a non-restoring divider with config specified in [Spec]. The width of the
        input arguments is defined with [Spec.width]. The divider can operate on signed or
        unsigned arguments as defined in [Spec.signed] and performs truncated division
        (which aligns with default OCaml behaviour of [Int.( / )] and [Int.( mod )]).

        The delay of the divider depends on the architecture and the signedness. Let [n]
        be the number of quotient bits computed: [n = Spec.width] for unsigned dividers
        and [n = Spec.width + 1] for signed dividers (whose [quotient] and [remainder]
        have one extra bit, as the quotient of the most negative value by -1 is not
        representable in [Spec.width] bits).
        The result is available [n] cycles after [start] in [Pipelined] mode, [n + 1]
        cycles after [start] in [Iterative] mode (one extra cycle to load the operands),
        and in the same cycle in [Combinational] mode.

        Three divider architectures are supported as set in [Spec.architecture]. In
        [Iterative] mode, only one operation per [n + 1] cycles is supported. If [start]
        is asserted prior to the completion of the previous result, that operation is
        aborted and the new operation commences. [start] can be asserted on the same
        cycle that [valid] is high. [valid] stays high, holding the result, until the next
        [start].

        In [Pipelined] or [Combinational] mode, one operation can be performed every
        cycle. In this mode [start] informs the divider that the inputs are valid. In
        [Combinational] mode, [valid] is assigned to start and outputs are updated in the
        same cycle. In [Pipelined] mode, [valid] will be asserted [n] cycles after [start]
        with the result of the divide. *)

    val create : Scope.t -> Interface.Create_fn(I)(O).t

    val hierarchical
      :  ?instance:string
      -> ?name:string
      -> Scope.t
      -> Signal.t I.t
      -> Signal.t O.t
  end
end
