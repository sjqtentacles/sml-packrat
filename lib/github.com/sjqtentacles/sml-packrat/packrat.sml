(* packrat.sml

   Implementation of the PACKRAT signature.

   A `'a peg` is a function `ctx -> int -> 'a result`: given the state of the
   running parse and a start position, it either succeeds (value + next
   position) or fails. Everything a parse mutates lives in its `ctx`, so a
   parse started from inside another one (say, by a `map` action) leaves the
   outer one alone.

   Furthest failure. Every primitive failure goes through `fail`, which raises
   `far` to its position; the position inside an intermediate `Err` is not
   used. Failures inside a `notP` are not errors and are not recorded.

   Memoization. Each `rule` owns a monomorphic array per running parse, indexed
   by position and holding `'a entry option`. The arrays belong to the rule and
   not to `ctx`, so they are freed with it: a grammar may build rules while it
   runs (inside `delay`). The same machinery detects left recursion: a position
   whose entry is `InProgress` was re-entered before producing a result. *)

structure Packrat :> PACKRAT =
struct
  datatype 'a result = Ok of 'a * int | Err of int

  (* The state of one parse. *)
  type ctx = {input : string,
              far : int ref,          (* furthest failure so far, or ~1 *)
              hits : int ref,         (* memo hits; also identifies the parse *)
              running : bool ref}     (* false once the parse has ended *)

  type 'a peg = ctx -> int -> 'a result

  exception LeftRecursion of string

  fun note (ctx : ctx) pos =
      if pos > !(#far ctx) then #far ctx := pos else ()
  fun fail ctx pos = (note ctx pos; Err pos)

  (* ---- terminals ---- *)

  fun litc pred = fn (ctx : ctx) => fn pos =>
      let val s = #input ctx in
        if pos < String.size s andalso pred (String.sub (s, pos))
        then Ok (String.sub (s, pos), pos + 1) else fail ctx pos
      end

  fun chr c = litc (fn c' => c' = c)

  fun anyc ctx pos = litc (fn _ => true) ctx pos

  fun str s = fn (ctx : ctx) => fn pos =>
      let val n = String.size s in
        if pos + n <= String.size (#input ctx)
           andalso String.substring (#input ctx, pos, n) = s
        then Ok (s, pos + n) else fail ctx pos
      end

  (* ---- combinators ---- *)

  fun ret x = fn (_ : ctx) => fn pos => Ok (x, pos)

  fun map f p = fn (ctx : ctx) => fn pos =>
      (case p ctx pos of Ok (a, p') => Ok (f a, p') | Err e => Err e)

  fun seq p q = fn (ctx : ctx) => fn pos =>
      (case p ctx pos of
           Ok (a, p') => (case q ctx p' of Ok (b, p'') => Ok ((a, b), p'')
                                     | Err e => Err e)
         | Err e => Err e)

  fun seqL p q = map (fn (a, _) => a) (seq p q)
  fun seqR p q = map (fn (_, b) => b) (seq p q)

  fun alt p q = fn (ctx : ctx) => fn pos =>
      (case p ctx pos of Ok r => Ok r | Err _ => q ctx pos)

  fun opt p = fn (ctx : ctx) => fn pos =>
      (case p ctx pos of Ok (a, p') => Ok (SOME a, p') | Err _ => Ok (NONE, pos))

  (* greedy many; iterative so long inputs don't overflow *)
  fun many p = fn (ctx : ctx) => fn pos =>
      let fun loop (acc, cur) =
              (case p ctx cur of
                   Ok (a, next) =>
                     if next = cur then Ok (List.rev acc, cur)  (* no progress *)
                     else loop (a :: acc, next)
                 | Err _ => Ok (List.rev acc, cur))
      in loop ([], pos) end

  fun many1 p = map (op ::) (seq p (many p))

  fun andP p = fn (ctx : ctx) => fn pos =>
      (case p ctx pos of Ok _ => Ok ((), pos) | Err e => Err e)

  fun notP p = fn (ctx : ctx) => fn pos =>
      let
        val far = !(#far ctx)
        val r = p ctx pos
        val () = #far ctx := far
      in
        case r of Ok _ => fail ctx pos | Err _ => Ok ((), pos)
      end

  fun delay thunk = fn (ctx : ctx) => fn pos => (thunk ()) ctx pos

  (* ---- memoized rules ---- *)

  (* `Done` also holds the furthest failure seen while computing the result, so
     that a memo hit records the same failure as running the rule again. *)
  datatype 'a entry = Done of 'a result * int | InProgress

  fun 'a rule name (thunk : unit -> 'a peg) : 'a peg =
      let
        (* lazily built once, on first use *)
        val body : 'a peg option ref = ref NONE
        (* one array per parse, innermost parse first *)
        val memos : (ctx * 'a entry option array) list ref = ref []

        fun isOf (ctx : ctx) (c : ctx, _) = #hits c = #hits ctx

        fun search ctx =
            let
              val () = memos := List.filter (fn (c, _) => !(#running c)) (!memos)
            in
              case List.find (isOf ctx) (!memos) of
                  SOME (_, arr) => arr
                | NONE =>
                    let val arr = Array.array (String.size (#input ctx) + 1, NONE)
                    in memos := (ctx, arr) :: !memos; arr end
            end

        fun memoFor ctx =
            case !memos of
                m :: _ => if isOf ctx m then #2 m else search ctx
              | [] => search ctx

        fun getBody () =
            case !body of SOME b => b
                        | NONE => let val b = thunk () in body := SOME b; b end
      in
        fn (ctx : ctx) => fn pos =>
          let
            val arr = memoFor ctx
          in
            case Array.sub (arr, pos) of
                SOME (Done (r, far)) =>
                  (#hits ctx := !(#hits ctx) + 1; note ctx far; r)
              | SOME InProgress => raise LeftRecursion name
              | NONE =>
                  let
                    val () = Array.update (arr, pos, SOME InProgress)
                    val outer = !(#far ctx)
                    val () = #far ctx := ~1
                    val r = getBody () ctx pos
                    val far = !(#far ctx)
                    val () = note ctx outer
                    val () = Array.update (arr, pos, SOME (Done (r, far)))
                  in r end
          end
      end

  (* ---- driver ---- *)

  (* the hit counter of the parse that `memoHits` reports on *)
  val lastHits : int ref ref = ref (ref 0)

  fun parse p input =
      let
        val hits = ref 0
        val running = ref true
        val ctx = {input = input, far = ref ~1, hits = hits, running = running}
        val () = lastHits := hits
        val r = p ctx 0 handle e => (running := false; raise e)
        val () = running := false
        (* again: a nested parse may have replaced it *)
        val () = lastHits := hits
      in
        case r of Ok _ => r | Err _ => Err (!(#far ctx))
      end

  fun memoHits () = !(!lastHits)
end
