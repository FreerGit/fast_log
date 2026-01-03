let () =
  Alcotest.run
    "fast_log"
    [ ( "spsc_bounded"
      , [ Alcotest.test_case "drops when full" `Slow Queues.test_spsc_bounded_drops ] )
    ; ( "terminal logging"
      , [ Alcotest.test_case "Dev null" `Slow Term_logging.dev_null_test
        ; Alcotest.test_case "Log levels" `Slow Term_logging.log_level_test
        ] )
    ]
;;
