open Core_types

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

let ( let* ) = Result.bind
let invalid source line message = Error (Invalid_input { source; line; message })

let error_message = function
  | Invalid_input { source; line; message } ->
    let stream = match source with Events -> "events" | Trades -> "trades" in
    Printf.sprintf "%s line %d: %s" stream line message
  | Trade_mismatch { event_line; trade_line; recorded; replayed } ->
    let recorded =
      match recorded with Some row -> Printf.sprintf "%S" row | None -> "end of file"
    in
    Printf.sprintf
      "events line %d, trades line %d: recorded %s, replayed %S"
      event_line
      trade_line
      recorded
      replayed
  | Extra_trade { trade_line; recorded } ->
    Printf.sprintf "trades line %d: extra recorded trade %S after replay ended" trade_line recorded
;;

let read_line channel =
  match In_channel.input_line channel with
  | Some row when String.ends_with ~suffix:"\r" row ->
    Some (String.sub row 0 (String.length row - 1))
  | row -> row
;;

let read_header source channel header =
  match read_line channel with
  | Some row when String.equal row header -> Ok ()
  | _ -> invalid source 1 (Printf.sprintf "expected CSV header %S" header)
;;

let decimal field value =
  match int_of_string_opt value with
  | Some n when String.equal value (string_of_int n) -> Ok n
  | _ -> Error (Printf.sprintf "%s must be a decimal integer in range, got %S" field value)
;;

let side = function
  | "BUY" -> Ok Side.Buy
  | "SELL" -> Ok Side.Sell
  | value -> Error (Printf.sprintf "side must be BUY or SELL, got %S" value)
;;

let quantity value =
  let* n = decimal "qty" value in
  if n > 0 then Ok (Qty.of_int n) else Error "qty must be positive"
;;

let parse_action id = function
  | "LIMIT", side_field, price_field, qty_field ->
    let* side = side side_field in
    let* ticks = decimal "price_ticks" price_field in
    let* qty = quantity qty_field in
    Ok (Sim.Limit { side; price = Price.of_ticks ticks; qty })
  | "MARKET", side_field, "", qty_field ->
    let* side = side side_field in
    let* qty = quantity qty_field in
    Ok (Sim.Market { side; qty })
  | "MARKET", _, _, _ -> Error "MARKET requires an empty price_ticks field"
  | "CANCEL", "", "", "" -> Ok (Sim.Cancel id)
  | "CANCEL", _, _, _ -> Error "CANCEL requires empty side, price_ticks and qty fields"
  | kind, _, _, _ -> Error (Printf.sprintf "unknown event kind %S" kind)
;;

let parse_event row =
  match String.split_on_char ',' row with
  | [ time_field; id_field; kind; side; price; qty ] ->
    let* time_us = decimal "time_us" time_field in
    if time_us < 0 then Error "time_us must be nonnegative"
    else (
      let* id = decimal "id" id_field in
      let id = Order_id.of_int id in
      let* action = parse_action id (kind, side, price, qty) in
      Ok { Sim.time_us; id; action })
  | _ -> Error "expected six comma-separated event fields"
;;

let apply_event book ~line ~last_time_us row =
  match parse_event row with
  | Error message -> invalid Events line message
  | Ok event when event.time_us < last_time_us ->
    invalid
      Events
      line
      (Printf.sprintf "time_us went backwards from %d to %d" last_time_us event.time_us)
  | Ok event ->
    (match Sim.apply book event with
     | book, executions -> Ok (event, book, executions)
     | exception Invalid_argument message -> invalid Events line message)
;;

let rec verify_trades channel ~event_line ~time_us ~total = function
  | [] -> Ok total
  | trade :: remaining ->
    let replayed = Sim.trade_to_csv ~time_us trade in
    (match read_line channel with
     | Some row when String.equal row replayed ->
       verify_trades channel ~event_line ~time_us ~total:(total + 1) remaining
     | recorded -> Error (Trade_mismatch { event_line; trade_line = total + 2; recorded; replayed }))
;;

let run ~events ~trades =
  let* () = read_header Events events Sim.event_csv_header in
  let* () =
    match trades with
    | Some channel -> read_header Trades channel Sim.trade_csv_header
    | None -> Ok ()
  in
  let rec loop book ~last_time_us ~event_count ~trade_count =
    let line = event_count + 2 in
    match read_line events with
    | None ->
      (match Option.bind trades read_line with
       | Some recorded -> Error (Extra_trade { trade_line = trade_count + 2; recorded })
       | None -> Ok { events = event_count; trades = trade_count; book })
    | Some row ->
      let* event, book, executions = apply_event book ~line ~last_time_us row in
      let* trade_count =
        match trades with
        | None -> Ok (trade_count + List.length executions)
        | Some channel ->
          verify_trades channel ~event_line:line ~time_us:event.time_us ~total:trade_count executions
      in
      loop book ~last_time_us:event.time_us ~event_count:(event_count + 1) ~trade_count
  in
  loop Book.empty ~last_time_us:0 ~event_count:0 ~trade_count:0
;;
