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

   Memoization. Each `rule` owns a monomorphic array per parse, indexed by
   position and holding `'a entry option`. `ctx` keeps the arrays of all rules
   in one list by wrapping each in an exception declared by its rule, which
   serves as a universal type. The same machinery detects left recursion: a
   position whose entry is `InProgress` was re-entered before producing a
   result. *)

structure Packrat :> PACKRAT =
struct
  datatype 'a result = Ok of 'a * int | Err of int

  (* The state of one parse. *)
  type ctx = {input : string,
              far : int ref,          (* furthest failure so far, or ~1 *)
              hits : int ref,         (* memo hits; also identifies the parse *)
              memos : exn list ref}   (* one wrapped memo array per rule used *)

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
        exception Memo of 'a entry option array
        (* lazily built once, on first use *)
        val body : 'a peg option ref = ref NONE
        (* the array used last and the `hits` cell of the parse it belongs to;
           saves the search through `memos` *)
        val last : (int ref * 'a entry option array) option ref = ref NONE

        fun search (ctx : ctx) =
            let
              fun go [] =
                    let val arr = Array.array (String.size (#input ctx) + 1, NONE)
                    in #memos ctx := Memo arr :: !(#memos ctx); arr end
                | go (Memo arr :: _) = arr
                | go (_ :: rest) = go rest
              val arr = go (!(#memos ctx))
            in last := SOME (#hits ctx, arr); arr end

        fun memoFor (ctx : ctx) =
            case !last of
                SOME (id, arr) => if id = #hits ctx then arr else search ctx
              | NONE => search ctx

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
        val ctx = {input = input, far = ref ~1, hits = hits, memos = ref []}
        val () = lastHits := hits
        val r = p ctx 0
        (* again: a nested parse may have replaced it *)
        val () = lastHits := hits
      in
        case r of Ok _ => r | Err _ => Err (!(#far ctx))
      end

  fun memoHits () = !(!lastHits)
end
