module Logger = Fast_log.Logger.Make (Fast_log.Spsc_unbounded.Make ())

let capturing_output () : Fast_log.Output.t * 'a Queue.t =
  let logs = Queue.create () in
  let write s =
    Stdlib.Printf.eprintf "fdsa\n";
    Queue.push s logs
  in
  let flush () = () in
  { write; flush }, logs
;;

let dev_null_test () =
  Logger.init ~outputs:[ Fast_log.Output.dev_null () ] ~level:Debug ();
  Alcotest.(check bool) "Didn't blow up, thats something." true true;
  Logger.stop ()
;;

let log_level_test () =
  let output, logs = capturing_output () in
  Logger.init ~outputs:[ output ] ~level:Warn ();
  [%log "Does not log"];
  [%log.debug "Does not log"];
  [%log.info "Does not log"];
  [%log.warn "Warn does log %s %d %f" "" 1 1.];
  [%log.error "Error does log"];
  Logger.stop ();
  Alcotest.(check int) "only warn + error logged" 2 (Queue.length logs)
;;
