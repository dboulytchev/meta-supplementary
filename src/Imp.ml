open Ostap
open GT

module Value =
  struct
    
    @type t =
    | Int      of int
    | Array    of t array
    | Sexp     of string * t array
    | Dyn
    with show

    let toPrintable v =
      let buf    = Buffer.create 256 in
      let put  s = Buffer.add_string buf s in
      let rec putA a =
        ignore @@
           Array.fold_left
             (fun first v ->
               if first then inner v else (put ", "; inner v);
               false
             )
             true
             a
      and inner = function
      | Int   n -> put @@ string_of_int n
      | Array a -> put "["; putA a; put "]"
      | Sexp ("nil", [||]) -> put "{}"
      | Sexp ("cons", [|h; t|]) ->
         let rec fringe = function
         | Sexp ("nil", _) -> put "}"
         | Sexp ("cons", [|h; t|]) ->
            put ", "; inner h; fringe t
         in
         put "{"; inner h; fringe t 
      | Sexp (tag, args) ->
         if Array.length args = 0
         then put tag
         else (
           put (tag ^ " (");
           putA (args);
           put (")")
         )
      | Dyn -> put "?"
      in
      inner v;
      Buffer.contents buf
      
    module Printable =
      struct
        @type t = string with show
      end

    let rec dyn = function
    | Dyn      -> true
    | Int   _  -> false
    | Sexp (_, vs) | Array vs -> Array.exists dyn vs

    let rec join v1 v2 =
      match v1, v2 with
      | Int x , Int y when x = y ->
         Int x
      | Array xs, Array ys when Array.length xs = Array.length ys ->
         Array (Array.init (Array.length xs) (fun i -> join xs.(i) ys.(i)))
      | Sexp (t1, xs), Sexp (t2, ys) when t1 = t2 && Array.length xs = Array.length ys ->
         Sexp (t1, Array.init (Array.length xs) (fun i -> join xs.(i) ys.(i)))
      | _ -> Dyn

    let (!?) = function
    | Int n -> n
    | v     -> invalid_arg (Printf.sprintf "integer value expected in evalBinop but %s is provided" (show(Printable.t) @@ toPrintable v))
        
    let int   n   = Int n 
    let array a   = Array a
    let sexp  t a = Sexp (t, a)
    
    let checkArray a cont =
      match a with
      | Array v | Sexp (_, v) -> cont v
      | _       -> invalid_arg (Printf.sprintf "array value expected in length but %s is provided" (show(Printable.t) @@ toPrintable a))
    

    let checkIndex a i cont =
      let len = Array.length a in
      if i >= 0 && i < len
      then cont ()
      else invalid_arg (Printf.sprintf "array index %d is out of bounds [0..%d)" i len)
    
    let length a     = int @@ checkArray a Array.length    
    let elem   a i   = checkArray a (fun a -> a.(!? i))
    let subst  a ivs =
      checkArray a
        (fun orig ->
           let orig' = Array.copy orig in
           List.iter
             (fun (i, v) ->
                let i = !? i in               
                checkIndex orig' i (fun _ -> orig'.(i) <- v);
             ) ivs;
           (match a with Sexp (t, _) -> Sexp (t, orig') | _ -> Array orig')
        )

    ostap (
      parse:
        n:DECIMAL                                {Int n}
      | "[" vs:!(Util.list0)[parse]          "]" {Array (Array.of_list vs)}
      | "{" vs:!(Util.list0)[parse]          "}" {
           List.fold_right (fun elem acc -> Sexp ("cons", [|elem; acc|])) vs (Sexp ("nil", [||]))
      } 
      | t:UIDENT args:(-"(" !(Util.list)[parse] -")")?
                     {Sexp (t, match args with None -> [||] | Some vs -> Array.of_list vs)}
      | "?"                                      {Dyn} 
    )
    
  end

module State =
  struct
    
    exception Undefined_variable of string
    
    module M = Map.Make (String)
      
    type t = Value.t M.t list

    let equals st1 st2 =
      let id x = x in
      let equals st1 st2 =
        let bs1 = M.bindings st1 in
        let bs2 = M.bindings st2 in
        (List.length bs1 = List.length bs2) &&
        (List.for_all
           id
           (List.map (fun (x, y) -> 0 = Stdlib.compare x y) (List.combine bs1 bs2))
        )
      in
      (List.length st1 = List.length st2) &&
      (List.for_all
         id
         (List.map (fun (x, y) -> equals x y) (List.combine st1 st2))
      )
    
    let toPrintable s = List.map (fun s -> List.map (fun (name, v) -> name, Value.toPrintable v) (M.bindings s)) s
  
    let empty = [M.empty]
    let rec set st name value =
      match st with
      | [m]           -> [M.add name value m]
      | top :: others ->
         (match M.find_opt name top with
          | Some _ -> (M.add name value top) :: others
          | None   -> top :: (set others name value)
         )
    
    let rec get st name =
      match st with
      | [] -> raise (Undefined_variable name)
      | top :: others ->
         (match M.find_opt name top with
          | Some x -> x
          | None   -> get others name
         )
    
    let peep state x =
      try Printf.printf "%s=%s\n" x (show(Value.Printable.t) @@ Value.toPrintable @@ get state x) with
      | Undefined_variable _ -> Printf.printf "%s undefined\n" x

    let enterScope scope state = let [s] = scope in s::state
    let leaveScope (_::state) = state
    
    let diff st1 st2 =
      if List.length st1 <> List.length st2
      then invalid_arg "diff: telescopes have different depths"
      else 
        let diff st st' =
          List.fold_left
            (fun diffed (x, w) ->
              match M.find_opt x st' with
              | None                    -> M.add x w diffed
              | Some v when Value.dyn v -> M.add x w diffed
              | _                       -> diffed
            )
            M.empty
            (M.bindings st)
        in
        List.map (fun (st1, st2) -> diff st1 st2) @@ List.combine st1 st2
      
    let join st1 st2 =
      if List.length st1 <> List.length st2
      then invalid_arg "join: telescopes have different depths"
      else
        let join st st' =
          List.fold_left
            (fun joined (x, v) ->
              match M.find_opt x st' with
              | Some w -> M.add x (Value.join v w) joined
              | _ -> joined
            )
            M.empty
            (M.bindings st)
        in
        List.map (fun (st1, st2) -> join st1 st2) (List.combine st1 st2)
    
    let residualize r z state =
      let visible =
        List.fold_left
          (fun acc m ->
            List.fold_left
              (fun acc (name, value) ->
                match M.find_opt name acc with
                | Some _ -> acc
                | None   -> M.add name value acc
              )
              acc
              (M.bindings m)
          )
          M.empty
          state
      in      
      List.fold_left
        (fun acc (x, v) -> r acc x v)
        z
        (M.bindings visible)
    
    module Printable =
      struct
        @type t = (string * Value.Printable.t) list list with show
      end

    let parse s =
      Util.parse
        (object (self: 'self)
           inherit Matcher.t s
           inherit Util.Lexers.decimal s
           inherit Util.Lexers.uident [] s
           inherit Util.Lexers.lident [] s
           inherit Util.Lexers.skip [
                       Matcher.Skip.whitespaces " \t\n\r";
                   ] s
         end) 
        (ostap (
             bs:!(Util.list)[ostap (LIDENT -"=" !(Value.parse))] EOF {
                 List.fold_left (fun st (x, v) -> set st x v) empty bs 
             }      
        ))
  
  end

module Expr =
  struct
  
    @type t =
    | Var    of string
    | Const  of int    
    | Binop  of string * t * t
    | Array  of t array
    | Elem   of t * t
    | Length of t
    | Subst  of t * (t * t) list
    | Sexp   of string * t array
    | Call   of string * t list
    with show
    
    @type assoc = No | Left | Right with show
    
    let prio = function
    | "!!" -> 1
    | "&&" -> 2
    | "==" -> 3
    | "!=" -> 3
    | "<=" -> 3
    | "<"  -> 3
    | ">=" -> 3
    | ">"  -> 3
    | "+"  -> 4
    | "-"  -> 4
    | "*"  -> 5
    | "/"  -> 5
    | "%"  -> 5
    | _    -> 0
    
    let assoc = function
    | "!!" -> Left
    | "&&" -> Left
    | "==" -> No
    | "!=" -> No
    | "<=" -> No
    | "<"  -> No
    | ">=" -> No
    | ">"  -> No
    | "+"  -> Left
    | "-"  -> Left
    | "*"  -> Left
    | "/"  -> Left
    | "%"  -> Left
    | _    -> No
  
    let pretty expr =
      let open Formeat in
      let top = ("", No) in
      let rec pretty (context, position) = function 
      | Var    x         -> string x
      | Const  n         -> string @@ string_of_int n
      | Binop (op, l, r) ->
         let lp = pretty (op, Left ) l in
         let rp = pretty (op, Right) r in
         let base = hovbox @@
                      listBy space [lp; string op; rp]
         in
         if prio op < prio context then rbr base
         else if prio op = prio context && assoc op <> position then rbr base
         else base
      | Array (es)      -> hovbox (sqbr @@ list (List.map (pretty top) @@ Array.to_list es))
      | Sexp (t, es) ->
         if Array.length es > 0
         then hovbox
                (seq [
                     string (t ^ " ");  
                     rbr @@ list (List.map (pretty top) @@ Array.to_list es)
                ])
         else string t
    
      | Elem  (a, i)    -> hovbox @@ listBy space [pretty top a; sqbr @@ pretty ("", No) i] 
      | Length e        -> hovbox @@ seq [pretty top e; string ".length"] 
      | Subst  (t, ivs) -> hovbox (sqbr @@ seq [pretty top t;
                                                space;
                                                string "with";
                                                space;
                                                list @@ List.map (fun (i, v) -> listBy space [pretty top i; string "="; pretty top v]) ivs
                             ])
      | Call (f, args) ->
         hovbox (string f |> space |> rbr (list (List.map (pretty top) args)))
      in
      pretty top expr
    
    let evalBinop xv yv =
      let open Value in
      let xv, yv = !? xv, !? yv in
      let i2b x = if x <> 0 then 1 else 0     in
      let b2i   = function true -> 1 | _ -> 0 in
      function
      | "!!" -> int @@ i2b (i2b xv + i2b yv)
      | "&&" -> int @@ i2b (i2b xv * i2b yv)
      | "==" -> int @@ b2i (xv =  yv)
      | "!=" -> int @@ b2i (xv <> yv)
      | "<=" -> int @@ b2i (xv <= yv)
      | "<"  -> int @@ b2i (xv <  yv)
      | ">=" -> int @@ b2i (xv >= yv)
      | ">"  -> int @@ b2i (xv >  yv)
      | "+"  -> int @@ xv + yv
      | "-"  -> int @@ xv - yv
      | "*"  -> int @@ xv * yv
      | "/"  -> int @@ xv / yv
      | "%"  -> int @@ xv mod yv
    
    let eval env state expr =
      let rec eval state = function
      | Var   x -> State.get state x
      | Const x -> Value.Int x
      | Binop (op, x, y) -> evalBinop (eval state x) (eval state y) op
      | Length a         -> Value.length @@ eval state a
      | Elem  (a, i)     -> Value.elem  (eval state a) (eval state i)
      | Subst (a, ivs)   -> Value.subst (eval state a) (List.map (fun (i, v) -> eval state i, eval state v) ivs)
      | Array es         -> Value.Array (Array.map (eval state) es)
      | Sexp (t, es)     -> Value.Sexp (t, Array.map (eval state) es)
      | Call (f, args)   ->
         (match env f with
          | Some f -> f state (List.map (eval state) args)
          | None   -> invalid_arg (Printf.sprintf "called %s is not a function" f)
         )
      in
      eval state expr
    
    let rec residualizeValue base = function
    | Value.Dyn      -> base
    | Value.Array vs -> Array (Array.mapi (fun i v -> residualizeValue (Elem (base, Const i)) v) vs)
    | Value.Sexp (t, vs) -> Sexp (t,  Array.mapi (fun i v -> residualizeValue (Elem (base, Const i)) v) vs)
    | Value.Int   n  -> Const n

    let rec spec state = function
    | Var x as expr -> 
       (try
          let value = State.get state x in
          (value, residualizeValue expr value) 
        with
          State.Undefined_variable _ -> (Value.Dyn, Var x)
       )
    
    | Const x as expr -> (Value.Int x, expr)
    
    | Binop (op, x, y) ->
       let (xv', x'), (yv', y') = spec state x, spec state y in
       (match xv', yv' with
        | Value.Int xv, Value.Int yv ->
           let v = evalBinop xv' yv' op in
           (v, Const (Value.(!?) v)) 
        | _, _ -> (Value.Dyn, Binop (op, x', y'))
       )

    | Array es ->
       let esv, ese = Array.split @@ Array.map (spec state) es in     
       Value.Array esv, Array ese
    
    | Sexp (t, es) ->
       let esv, ese = Array.split @@ Array.map (spec state) es in
       Value.Sexp (t, esv), Sexp (t, ese)

    | Length e ->
       let ev, ee = spec state e in
       (match ev with
        | Value.Array es | Value.Sexp (_, es) ->
           let len = Array.length es in
           Value.Int len, Const len        
        | _ -> Value.Dyn, Length ee        
       )
    
    | Elem (a, i) ->
       (match spec state a, spec state i with
        | (Value.Array es, ee), (Value.Int i, ie) ->
           es.(i), (match ee, ie with
                    | Array ee, Const i -> ee.(i)
                    | _, _ -> Elem (ee, ie)
                   )
        | (_, a'), (_, i') -> Value.Dyn, Elem (a', i')
       )
    
    | Subst (a, ivs) ->
       let av  , ae   = spec state a in
       let vivs, eivs =
         List.split @@
         List.map
           (fun (i, v) ->
             let iv, ie = spec state i in
             let vv, ve = spec state v in
             (iv, vv), (ie, ve)
           )
           ivs
       in
       let v =
         match av with
         | Value.Array vec ->
            List.fold_left
              (fun acc (i, v) ->
                  match i with
                  | Value.Int n ->
                     (match acc with
                      | Value.Array a -> a.(n) <- v; acc
                      | _             -> Value.Dyn
                     )
                  | _ ->
                     (match acc with
                      | Value.Array a -> Value.Array (Array.init (Array.length a) (fun _ -> Value.Dyn))
                      | _             -> Value.Dyn
                     )
              )
              av
              vivs
            
         | Value.Sexp (t, vec) ->
            List.fold_left
              (fun acc (i, v) ->
                  match i with
                  | Value.Int n ->
                     (match acc with
                      | Value.Sexp (_, a) -> a.(n) <- v; acc
                      | _                 -> Value.Dyn
                     )
                  | _ ->
                     (match acc with
                      | Value.Sexp (t, a) -> Value.Sexp (t, Array.init (Array.length a) (fun _ -> Value.Dyn))
                      | _                 -> Value.Dyn
                     )
              )
              av
              vivs
                     
         | _ -> Value.Dyn
       in 
       (v, Subst (ae, eivs))
  end

module Pattern =
  struct

    @type t =
    | Wildcard
    | Const of int
    | Array of t list
    | Sexp  of string * t list
    | Bind  of string * t
    with show

    let rec pretty patt =
      let open Formeat in
      match patt with
      | Wildcard     -> string "_"
      | Const n      -> string @@ string_of_int n
      | Array ps     -> sqbr @@ list @@ List.map pretty ps
      | Sexp (t, []) -> string t
      | Sexp (t, ps) -> seq [string t; space; rbr @@ list @@ List.map pretty ps]
      | Bind (x, p)  -> seq [string x; string "@"; pretty p]

    let rec matchValue scope value = function
    | Wildcard     -> Some scope
    | Const n      -> (match value with Value.Int m when m = n -> Some scope | _ -> None)
    | Array ps     -> (match value with Value.Array vs -> matchValues scope vs ps | _ -> None)
    | Sexp (t, ps) -> (match value with Value.Sexp (t', vs) when t = t' -> matchValues scope vs ps | _ -> None)
    | Bind (x, p)  -> matchValue (State.set scope x value) value p
    and matchValues scope vs ps =
      if Array.length vs <> List.length ps
      then None
      else List.fold_left
             (function
              | None       -> fun _      -> None
              | Some scope -> fun (v, p) -> matchValue scope v p
             )
             (Some scope) @@ List.combine (Array.to_list vs) ps

    type specMatch =
    | Match    of State.t
    | CanMatch of State.t
    | CantMatch
     
    let rec spec scope value = function
    | Wildcard -> Match scope
    | Const n  ->
       (match value with
        | Value.Int k when k = n -> Match scope
        | Value.Dyn              -> CanMatch scope
        | _                      -> CantMatch 
       )
    | Array ps ->
       (match value with
        | Value.Array vs when Array.length vs = List.length ps ->
           specValues scope ps vs        
        | Value.Dyn -> CanMatch scope
        | _         -> CantMatch
       )
    | Sexp (t, ps) ->
       (match value with
        | Value.Sexp (t', vs) when t = t' && Array.length vs = List.length ps ->
           specValues scope ps vs
        | Value.Dyn -> CanMatch scope
        | _         -> CantMatch
       )
    | Bind (x, p)  ->
       (match spec scope value p with
        | Match    scope' -> Match    (State.set scope' x value)
        | CanMatch scope' -> CanMatch (State.set scope' x value)   
        | CantMatch       -> CantMatch
       )
    and specValues scope ps vs =
      List.fold_left
        (fun acc (p, v) ->
          match acc with
          | CantMatch      -> CantMatch
          | CanMatch scope ->
             (match spec scope v p with
              | CantMatch         -> CantMatch
              | CanMatch _ as res -> res
              | Match scope'      -> CanMatch scope'
             )
          | Match scope -> spec scope v p
        )
        (Match scope)
        (List.combine ps (Array.to_list vs))
    
  end

module Stmt =
  struct

    @type t =
    | Assn   of string * Expr.t
    | Seq    of t * t
    | Skip
    | If     of Expr.t * t * t
    | While  of Expr.t * t
    | Do     of t * Expr.t
    | Switch of Expr.t * (Pattern.t * t) list
    | Scope  of (string * string list * t) list * t
    | Return of Expr.t option
    with show

    let rec pretty stmt =
      let open Formeat in
      match stmt with
      | Assn (x, e) ->
         hovbox @@
           listBy space [string x; string "="; Expr.pretty e]
      | Seq (l, r) ->
         let rec fringe acc = function
         | Seq (l, r) -> fringe (fringe acc r) l
         | stmt       -> stmt::acc
         in         
         vbox (
           string "{" |> space |>
           listBy (string ";" |> space) @@ List.map pretty (fringe [] stmt)    
         ) |> nl |> string "}"    
      | Skip -> string "skip"
      | If (c, t, e) ->
         hovbox (
           string "if " |> (rbr @@ Expr.pretty c) |> space |>
           cvbr (pretty t) |> space |>
           string "else " |> cvbr (pretty e)  
           )
      | Return None ->
         string "return;"
      | Return (Some e) ->
         hovbox (string "return" |> space |> Expr.pretty e |> string ";")
      | While (c, b) ->
         hovbox (
           string "while " |> (rbr @@ Expr.pretty c) |> space |>
           pretty b    
         )
      | Do (b, c) ->
         hovbox (
           string "do " |> space |> pretty b |> space |>
           string "while " |> rbr (Expr.pretty c)
         )
      | Switch (s, brs) ->
         hovbox (
          string "switch " |> (rbr @@ Expr.pretty s) |> space |>
          vbox (
            string "(" |> space |>
            (seq @@ List.map prettyBranch brs)
          ) |> nl |> string "}"
           )
    and prettyBranch (p, br) =
      let open Formeat in
      hovbox (
        string "case " |> (Pattern.pretty p) |> string " -> " |> pretty br
      )

    exception Match_success of State.t
    exception DoReturn      of Value.t option
    
    let emptyEnv _ = None
    
    let eval state stmt =
      let rec eval env state =
        let open Value in
        function
        | Assn (x, e)  -> State.set state x (Expr.eval env state e)
        | Seq  (l, r)  -> eval env (eval env state l) r
        | Skip         -> state
        | If (c, t, e) -> eval env state (if !?(Expr.eval env state c) <> 0 then t else e)
        | While (c, b) as w ->
           if !?(Expr.eval env state c) = 0
           then state
           else eval env (eval env state b) w                 
        | Do (b, c) as w -> eval env state (Seq (b, While (c, b)))
        | Return None     -> raise (DoReturn None)
        | Return (Some e) -> raise (DoReturn (Some (Expr.eval env state e)))
        | Scope (fs, b) ->
           let env' = Stdlib.ref (fun _ -> None) in
           env' :=
             List.fold_left
               (fun acc (name, args, body) ->
                 (fun f ->
                    if f = name
                    then
                      Some
                      (fun state fargs ->
                        if List.length fargs <> List.length args
                        then invalid_arg (Printf.sprintf "function %s expects %d arguments but %d specified" name (List.length args) (List.length fargs))
                        else
                          let state' =
                            List.fold_left
                              (fun scope (name, v) -> State.set scope name v)
                              State.empty
                              (List.combine args fargs)
                          in
                          try 
                            ignore (eval !env' state' body);
                            Value.Int 0
                          with
                          | DoReturn None     -> Value.Int 0
                          | DoReturn (Some v) -> v
                      )
                    else acc f
                 )               
               )
               env
               fs;
           eval !env' state b
        | Switch (s, bs) ->
           let v = Expr.eval env state s in
           (try
              ignore @@
                List.fold_left
                  (fun state (p, b) ->
                    match Pattern.matchValue State.empty v p with
                    | Some scope -> raise (Match_success (State.leaveScope @@ eval env (State.enterScope scope state) b))
                    | None -> state
                  ) state bs;
              invalid_arg (Printf.sprintf "match failure on %s" (show(Value.Printable.t) @@ Value.toPrintable v))
            with Match_success state -> state
           )
      in
      eval emptyEnv state stmt
    
    let residualizeAfter state stmt =
      State.residualize
        (function
           Skip -> fun x v -> Assn (x, Expr.residualizeValue (Expr.Var x) v)
         | acc  -> fun x v -> Seq  (acc, Assn (x, Expr.residualizeValue (Expr.Var x) v))
        )
        stmt
        state
    
    let residualizeBefore state stmt =
      match residualizeAfter state Skip with
      | Skip -> stmt
      | s    -> Seq (s, stmt)

    exception Matched of ((Pattern.t * t) * State.t) list
                
    let rec spec state =
      function
      | Skip        -> (Skip, state)
      | Assn (x, e) ->
         let v, e' = Expr.spec state e in
         (if Value.dyn v then Assn (x, e') else Skip), State.set state x v
      | Seq (s1, s2) ->
         (match spec state s1 with
          | (Skip, state') -> spec state' s2
          | (s1' , state') ->
             (match spec state' s2 with
              | (Skip, state'') -> (s1', state'')
              | (s2' , state'') -> (Seq (s1', s2'), state'')
             )
         ) 
      | If (c, t, e) ->
         let cv, ce = Expr.spec state c in
         (match cv with
          | Value.Int v when v != 0 -> spec state t
          | Value.Int _             -> spec state e
          | _ ->
             let t', state'  = spec state t in
             let e', state'' = spec state e in
             let joined      = State.join state' state'' in
             If (ce, residualizeAfter (State.diff state'  joined) t',
                     residualizeAfter (State.diff state'' joined) e'),
             joined
         ) 
      | While (c, s) as w ->
         let cv, ce = Expr.spec state c in
         (match cv with
          | Value.Int v when v != 0 -> spec state (Seq (s, w)) 
          | Value.Int _             -> (Skip, state)
          | _ ->
             let state'      = fix s state        in
             let _, ce       = Expr.spec state' c in
             let s', state'' = spec state' s      in
             residualizeBefore
               (State.diff state state')
               (While (ce, residualizeAfter (State.diff state'' state') s')),
             state'
         ) 
      | Do (s, c) -> spec state (Seq (s, While (c, s)))
      | Switch (s, brs) ->
         let sv, se = Expr.spec state s in
         let scope  = State.empty       in
         let brs' =
           try
             List.fold_left
               (fun brs' (p, b) ->
                 match Pattern.spec scope sv p with
                 | Pattern.Match scope' ->
                    let b', state' = spec (State.enterScope scope' state) b in
                    raise (Matched (((p, b'), State.leaveScope state')::brs'))
                 | Pattern.CanMatch scope' ->
                    let b', state' = spec (State.enterScope scope' state) b in
                    ((p, b'), State.leaveScope state')::brs'
                 | Pattern.CantMatch -> brs'
               )
               []
               brs
           with Matched brs' -> brs'
         in
         let brs'    = List.rev brs' in
         let state'' =
           (match brs' with
            | []               -> invalid_arg "No residual programm due to match failure"
            | (_, state''):: tl ->
               List.fold_left (fun acc (_, st) -> State.join acc st) state'' tl
           )
         in
         let brs' =
           List.map
             (fun ((p, b), state') ->
               let diff = State.diff state' state'' in
               (*Printf.printf "state'=%s\n" (show(State.Printable.t) @@ State.toPrintable state');
               Printf.printf "state''=%s\n" (show(State.Printable.t) @@ State.toPrintable state'');
               Printf.printf "diff=%s\n" (show(State.Printable.t) @@ State.toPrintable diff); *)
               (p, residualizeAfter diff b)
             )
             brs'
         in
         Switch (se, brs'), state'' 
    and fix stmt state =
      let rec inner state =
        let state' = State.join state (snd @@ spec state stmt) in
        if State.equals state' state
        then state
        else inner state'
      in
      inner state
    
  end
  
module Parser =
  struct

    let binop =
      ostap (
          s:("!!" | "&&" | "==" | "!=" | "<=" | "<" | ">=" | ">" |
             "+"  | "-"  | "*"  | "/"  | "%") {Matcher.Token.repr s} 
        )
      
    let rec expression s =
      let binop op x y =
        match op with
        | ":" -> Expr.Sexp  ("cons", [|x; y|]) 
        | _   -> Expr.Binop (op, x, y)
      in
      let ops = Array.map
                  (fun (assoc, list) ->
                    assoc,           
                    List.map (fun op -> ostap ($(op)), binop op) list
                  )
                  [|
                    `Righta, [":"];
                    `Lefta , ["!!"]; 
                    `Lefta , ["&&"];
                    `Nona  , ["=="; "!="; "<="; "<"; ">="; ">"];
                    `Lefta , ["+" ; "-"];
                    `Lefta , ["*" ; "/"; "%"]; 
                  |]
      in
      let rec postfix s = ostap (
                            base:primary ops:("." %"length" {`Length} | "[" i:expression "]" {`Elem i})* {
                              List.fold_left (fun acc -> function
                                                         | `Length -> Expr.Length acc
                                                         | `Elem i -> Expr.Elem (acc, i)
                                             ) base ops
                            }
                          ) s     
      and primary s = ostap (
                          x:LIDENT args:(-"(" !(Util.list0)[expression] -")")? {
                                            match args with
                                            | None      -> Expr.Var x
                                            | Some args -> Expr.Call (x, args)
                                          }
                      |   c:DECIMAL                                                                         {Expr.Const c}
                        | "[" a:!(Util.list0)[expression] "]"                                                  {Expr.Array (Array.of_list a)}
                        | "{" a:!(Util.list0)[expression] "}" {
List.fold_right (fun elem acc -> Expr.Sexp ("cons", [|elem; acc|])) a (Expr.Sexp ("nil", [||]))
                        }
                        | t:UIDENT args:(-"(" !(Util.list)[expression] -")")? {
                                            Expr.Sexp (t, match args with Some args -> Array.of_list args | None -> [||])
                                          }
                      | "[" base:expression "with" ivs:!(Util.list)[ostap (expression -"=" expression)] "]" {Expr.Subst (base, ivs)}
                      | -"(" expression -")" 
                      ) s
      in  
      Util.expr (fun x -> x) ops postfix s

    let rec patternPrimary s =
      ostap (
        "_"                                            {Pattern.Wildcard}
      | n:DECIMAL                                      {Pattern.Const n }
      | "[" ps:!(Util.list0)[pattern] "]"              {Pattern.Array ps}
      | t:UIDENT ps:(-"(" !(Util.list)[pattern] -")")? {Pattern.Sexp (t, match ps with Some ps -> ps | None -> [])}
      | x:LIDENT p:(-"@" pattern)?                     {Pattern.Bind (x, match p with None -> Pattern.Wildcard | Some p -> p)}
      | "{" ps:!(Util.list0)[pattern] "}" {
List.fold_right (fun elem acc -> Pattern.Sexp ("cons", [elem; acc]))
                                   ps
                 (Pattern.Sexp ("nil", []))
}
      | -"(" pattern -")"
        ) s
    and pattern s =
      Util.expr (fun x -> x) (Array.map
                  (fun (assoc, list) ->
                    assoc,           
                    List.map (fun op -> ostap ($(op)), fun x y -> Pattern.Sexp ("cons", [x; y])) list
                  )
                  [|
                    `Righta, [":"];
                  |]) patternPrimary s
    
    let rec stmt s =
      let ostap (
        primary:
          %"skip"                       ";"? {Stmt.Skip   }
        | %"return" e:expression?       ";"? {Stmt.Return e}
        | d:LIDENT "=" s:expression     ";"? {Stmt.Assn (d, s)}
        | d:LIDENT op:binop "=" s:expression ";"?         {Stmt.Assn (d, Expr.Binop (op, Expr.Var (d), s))}
        | %"while" "(" c:expression ")" s:stmt            {Stmt.While (c, s)}
        | %"do" s:stmt %"while" "(" c:expression ")" ";"? {Stmt.Do (s, c)}
        | %"for" "(" i:stmt c:expression ";" s:stmt ")" b:stmt {
            Stmt.Seq (i, Stmt.While (c, Stmt.Seq (b, s)))
          }
        | %"if" s:ifPart {s}      
        | "{" fs:decl b:seq "}" ";"? {match fs with [] -> b | _ -> Stmt.Scope (fs, b) }
        | %"switch" "(" s:expression ")" "{"
             brs:(%"case" pattern -"->" stmt)+ 
          "}" {Stmt.Switch (s, brs)}
        | %"let" p:pattern "=" s:expression %"in" b:stmt {Stmt.Switch (s, [p, b])};
        ifPart: "(" c:expression ")" t:stmt e:elsePart? {
          Stmt.If (c, t, match e with None -> Stmt.Skip | Some s -> s)
        };
        elsePart: %"else" s:stmt {s} | %"elif" s:ifPart {s};
        seq: ss:primary+ {let rec fold = function
                                         | [h]     -> h
                                         | h :: tl -> Stmt.Seq (h, fold tl)
                          in
                          fold ss
                         };
        decl   : fundecl*;
        fundecl: %"fun" f:LIDENT "(" args:!(Util.list0)[ostap (LIDENT)] ")"
                 "{" body:stmt "}" { (f, args, body) }
        
      )
      in
      primary s
    
    let parse s =
      Util.parse
        (object (self: 'self)
           inherit Matcher.t s
           inherit Util.Lexers.decimal s
           inherit Util.Lexers.lident ["if"; "else"; "elif"; "while"; "do"; "for"; "skip"; "with"; "length"; "switch"; "case"; "let"; "in"; "return"] s
           inherit Util.Lexers.uident [] s
           inherit Util.Lexers.skip [
                       Matcher.Skip.whitespaces " \t\n\r";
                       Matcher.Skip.lineComment "--";
                       Matcher.Skip.nestedComment "(*" "*)"
                   ] s
       end)
      (ostap (stmt -EOF))
    
  end

module Setup =
  struct

    exception Invalid_arg of string
    
    type 'a ref = 'a Stdlib.ref

    let ref = Stdlib.ref
    
    let mode  : [`Run | `Spec | `None] ref = ref `None
    let infile: string ref  = ref ""
    let input : State.t ref = ref State.empty

    let init () =
      let n = Array.length Sys.argv - 1 in
      let rec parse i =
        if i <= n
        then 
          match Sys.argv.(i) with
          | "--run"   -> mode := `Run; parse (i+1)
          | "--spec"  -> mode := `Spec; parse (i+1)
          | "--input" ->
             if i+1 <= n then (input := (match State.parse Sys.argv.(i+1) with
                                         | `Ok st     -> st
                                         | `Fail errs -> raise (Invalid_arg (Printf.sprintf "error parsing input state: %s" errs))
                                        );
                               parse (i+2))
             else raise (Invalid_arg "input specification expected after --input")
          | other -> infile := other; parse (i+1)
      in
      parse 1

    let getFile () =
      match !infile with
      | ""   -> raise (Invalid_arg "input file not specified")
      | file -> file
      
    let getMode () =
      match !mode with
      | `None -> raise (Invalid_arg "running mode not specified")
      | mode  -> mode
    
    let getInput () = !input
      
  end

let _ =
  try
    Setup.init ();
    (match Parser.parse @@ Util.read (Setup.getFile ()) with
     | `Ok stmt ->
        (match Setup.getMode () with
         | `Run  -> Printf.printf "%s\n" @@ show (State.Printable.t) (State.toPrintable @@ Stmt.eval (Setup.getInput ()) stmt)
         | `Spec -> 
            let (stmt', state') = Stmt.spec (Setup.getInput ()) stmt in
            let stmt'' = Stmt.residualizeAfter state' stmt' in
            Printf.printf "%s\n" @@ Formeat.to_string (match stmt'' with
                                                       | Stmt.Seq _ -> Stmt.pretty stmt''
                                                       | _          -> let open Formeat in
                                                                       vbox (
                                                                         string "{" |> space |>
                                                                         Stmt.pretty stmt''
                                                                       ) |> nl |> string "}"
                                                      )
        )
     | `Fail errs -> Printf.eprintf "ERROR: %s\n" errs
    )
  with
  | Setup.Invalid_arg        err -> Printf.eprintf "ERROR: %s\n" err
  | State.Undefined_variable x   -> Printf.eprintf "ERROR: undefined vriable \"%s\"\n" x
  | exn                          -> Printf.eprintf "%s\n" @@ Printexc.to_string exn
