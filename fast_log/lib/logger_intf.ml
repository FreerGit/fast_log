module type S = sig
  type _ ty =
    | TInt : int ty
    | TFloat : float ty
    | TBool : bool ty
    | TString : string ty
    | TChar : char ty
    | TCustom : (Buffer.t -> 'a -> unit) -> 'a ty

  (** A single log argument, existentially quantified.
    
    The type witness ['a ty] proves what type the value has,
    enabling type-safe printing on the consumer thread. *)
  type arg = Arg : 'a ty * 'a -> arg

  type level =
    | Debug
    | Info
    | Warn
    | Error

  (** [log format args] enqueues a log entry.
        
    The [format] string contains placeholders like [%d], [%f], [%a], etc.
    The [args] array must match the placeholders in order.
    
    Typically called via the [[%log ...]] PPX extension:
    
    {[
      type user = { name : string; id : int } [@@deriving log_printer]
      
      let alice = { name = "Alice"; id = 42 } in
      [%log "User %a logged in at %f" (alice : user) (Unix.gettimeofday ())]
    ]} *)
  val log : level -> string -> arg array -> unit

  (** [init ()] starts the logger.
    
    - Spawns the consumer domain
    - Begins processing log entries asynchronously
    
    Must be called before any logging occurs. *)
  val init : outputs:Output.t list -> level:level -> unit -> unit

  (** [stop ()] gracefully shuts down the logger.
    
    - Signals the consumer to stop
    - Waits for it to finish processing remaining entries
    - Joins the consumer domain
    
    After calling [stop], no more logs will be processed. *)
  val stop : unit -> unit

  module Logger_Internal : sig
    val log0 : level -> string -> unit
    val log1 : level -> string -> arg -> unit
    val log2 : level -> string -> arg -> arg -> unit
    val log3 : level -> string -> arg -> arg -> arg -> unit
    val log4 : level -> string -> arg -> arg -> arg -> arg -> unit
    val log5 : level -> string -> arg -> arg -> arg -> arg -> arg -> unit
    val log6 : level -> string -> arg -> arg -> arg -> arg -> arg -> arg -> unit
  end
end
