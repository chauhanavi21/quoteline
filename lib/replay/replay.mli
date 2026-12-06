(** Replay recorded order events through the matching engine. *)

type source = Events | Trades

type error =
  | Invalid_input of { source : source; line : int; message : string }
  | Trade_mismatch of
      { event_line : int
      ; trade_line : int
      ; recorded : string option
      ; replayed : string
      }
  | Extra_trade of { trade_line : int; recorded : string }

type summary =
  { events : int
  ; trades : int
  ; book : Book.t
  }

(** Start from an empty book and apply [events] in file order. Accepts the
    unquoted decimal CSV emitted by [quoteline run-sim], with LF or CRLF line
    endings. Timestamps must be nonnegative and nondecreasing. Equal timestamps
    retain file order. Limit and market orders require positive quantities.

    With [trades], compare every execution against the next recorded row and
    require the trade log to end when replay does. Errors identify the first
    failure in replay order. Line numbers start at 1 and include the header.

    The caller owns both channels. The replay retains the current book and the
    executions from the current event. I/O errors propagate to the caller. *)
val run : events:in_channel -> trades:in_channel option -> (summary, error) result

val error_message : error -> string
