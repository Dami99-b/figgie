open! Core
open! Async
open Figgie

(* What the server and a player's terminal say to each other, over Async RPC. *)

module Update = struct
  type result_line =
    { name : string
    ; goal_cards : int
    ; cents : int
    }
  [@@deriving sexp, bin_io]

  type t =
    | Seated of
        { seat : int
        ; names : string array
        }
    | Table of
        { view : View.t
        ; seconds_left : int
        ; news : string
        }
    | Finished of
        { deck : Deck.t
        ; results : result_line list
        }
  [@@deriving sexp, bin_io]
end

(** Sit down with a name and receive everything that player is allowed to see. *)
let join =
  Rpc.Pipe_rpc.create
    ~name:"join"
    ~version:1
    ~bin_query:String.bin_t
    ~bin_response:Update.bin_t
    ~bin_error:Error.Stable.V2.bin_t
    ()
;;

let act =
  Rpc.Rpc.create
    ~name:"act"
    ~version:1
    ~bin_query:Action.bin_t
    ~bin_response:[%bin_type_class: (unit, Reject.t) Result.t]
    ~include_in_error_count:Only_on_exn
;;
