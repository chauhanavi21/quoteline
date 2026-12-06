open Core_types

let event_header = "time_us,id,kind,side,price_ticks,qty"
let trade_header = "time_us,taker,maker,taker_side,price_ticks,qty"

let event_rows =
  [ "0,1,LIMIT,SELL,101,4"
  ; "0,2,LIMIT,SELL,101,6"
  ; "1,3,MARKET,BUY,,7"
  ; "1,4,LIMIT,BUY,100,2"
  ; "2,1,CANCEL,,,"
  ; "2,2,CANCEL,,,"
  ; "3,5,MARKET,SELL,,4"
  ; "4,6,LIMIT,SELL,103,1"
  ; "4,7,LIMIT,BUY,99,5"
  ]
;;

let trade_rows = [ "1,3,1,BUY,101,4"; "1,3,2,BUY,101,3"; "3,5,4,SELL,100,2" ]
let csv header rows = String.concat "\n" (header :: rows) ^ "\n"
let events = csv event_header event_rows

let with_csv contents f =
  let path, channel = Filename.open_temp_file ~mode:[ Open_binary ] "quoteline" ".csv" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel contents);
      In_channel.with_open_bin path f)
;;

let replay ?trades events =
  with_csv events (fun events ->
    match trades with
    | None -> Replay.run ~events ~trades:None
    | Some contents -> with_csv contents (fun trades -> Replay.run ~events ~trades:(Some trades)))
;;

let show_error = function
  | Error error -> print_endline (Replay.error_message error)
  | Ok _ -> failwith "expected replay to fail"
;;

let%test "recorded events reconstruct the final book, with or without trade verification" =
  let check = function
    | Ok { Replay.events = 9; trades = 3; book } ->
      Book.order_count book = 2
      && Book.levels book Buy = [ Price.of_ticks 99, Qty.of_int 5 ]
      && Book.levels book Sell = [ Price.of_ticks 103, Qty.of_int 1 ]
      && Book.check_invariants book = Ok ()
    | _ -> false
  in
  check (replay events)
  && check (replay ~trades:(csv trade_header trade_rows) events)
  && check
       (replay
          ~trades:(String.concat "\r\n" (trade_header :: trade_rows))
          (String.concat "\r\n" (event_header :: event_rows)))
;;

let%test "header-only logs represent an empty replay" =
  match replay ~trades:(csv trade_header []) (csv event_header []) with
  | Ok { Replay.events = 0; trades = 0; book } -> Book.order_count book = 0
  | _ -> false
;;

let%expect_test "reports changed, missing, and extra trades at their first divergent lines" =
  let altered = [ "1,3,1,BUY,101,4"; "1,3,2,SELL,101,3"; "3,5,4,SELL,100,2" ] in
  let missing = [ "1,3,1,BUY,101,4"; "1,3,2,BUY,101,3" ] in
  let extra = trade_rows @ [ "4,8,7,SELL,99,1" ] in
  List.iter (fun rows -> show_error (replay ~trades:(csv trade_header rows) events)) [ altered; missing; extra ];
  [%expect {|
    events line 4, trades line 3: recorded "1,3,2,SELL,101,3", replayed "1,3,2,BUY,101,3"
    events line 8, trades line 4: recorded end of file, replayed "3,5,4,SELL,100,2"
    trades line 5: extra recorded trade "4,8,7,SELL,99,1" after replay ended
    |}]
;;

let%expect_test "rejects invalid headers, event fields, and regressing timestamps" =
  show_error (replay "");
  show_error (replay ~trades:"wrong,header\n" events);
  let reject_row row = show_error (replay (csv event_header [ "2,1,LIMIT,BUY,99,1"; row ])) in
  List.iter
    reject_row
    [ "1,1,CANCEL,,,"
    ; "-1,1,CANCEL,,,"
    ; "2,1,CANCEL,BUY,,"
    ; "2,2,MARKET,SELL,99,1"
    ; "2,2,LIMIT,BUY,0x63,1"
    ; "2,2,LIMIT,BUY,99,0"
    ; "2,2,CANCEL,,"
    ];
  [%expect {|
    events line 1: expected CSV header "time_us,id,kind,side,price_ticks,qty"
    trades line 1: expected CSV header "time_us,taker,maker,taker_side,price_ticks,qty"
    events line 3: time_us went backwards from 2 to 1
    events line 3: time_us must be nonnegative
    events line 3: CANCEL requires empty side, price_ticks and qty fields
    events line 3: MARKET requires an empty price_ticks field
    events line 3: price_ticks must be a decimal integer in range, got "0x63"
    events line 3: qty must be positive
    events line 3: expected six comma-separated event fields
    |}]
;;

let%expect_test "identifies the event when the matching engine rejects an order" =
  show_error (replay (csv event_header [ "0,1,LIMIT,BUY,99,1"; "0,1,MARKET,SELL,,1" ]));
  show_error
    (replay
       (csv event_header [ Printf.sprintf "0,1,LIMIT,BUY,99,%d" max_int; "0,2,LIMIT,BUY,99,1" ]));
  [%expect {|
    events line 3: Book.add: duplicate order id 1
    events line 3: Qty.add: overflow
    |}]
;;
