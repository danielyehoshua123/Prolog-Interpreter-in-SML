(* --- Types Definitions --- *)
datatype token =
    TokAtom of string | TokVar of string | TokNum of string | TokString of string
  | True | False | PlaceHolder | Or | Query | ColonDash | Dot | Comma
  | LParen | RParen | LBracket | RBracket | Bar | Negation

datatype term =
    Const of string
  | Var of string
  | Compound of string * (term list)
  | List of term list * term option
datatype clause =
    Fact of term
  | Rule of term * (term list)
  | QueryClause of term list

exception ParseError of string

(* --- Tokenizer --- *)
val anonCounter = ref 0

fun freshAnon () = 
    let 
        val n = !anonCounter
        val _ = anonCounter := n + 1
    in 
        "_G" ^ Int.toString n
    end
fun isStringChar c = 
    Char.isAlphaNum c orelse
    c = #"+" orelse c = #"-" orelse c = #"?" orelse
    c = #"," orelse c = #"." orelse c = #":" orelse
    c = #"[" orelse c = #"]" orelse
    c = #"(" orelse c = #")" orelse
    c = #"|" orelse
    c = #"\n" orelse c = #"\t" orelse c = #" " orelse
    c = #"_" orelse c = #"'" orelse c = #";"

fun getStringChars [] = raise ParseError "unclosed string"
  | getStringChars (#"\"" :: rest) = []
  | getStringChars (c :: rest) = 
      if isStringChar c 
      then c :: getStringChars rest
      else raise ParseError "invalid character in string"

fun removeStringChars [] = raise ParseError "unclosed string"
  | removeStringChars (#"\"" :: rest) = rest
  | removeStringChars (c :: rest) = removeStringChars rest
fun isIdChar c = Char.isAlphaNum c orelse c = #"_" orelse c = #"'";
fun isAtomChar c = Char.isAlphaNum c orelse c = #"_" orelse c = #"'" orelse c = #"+";

fun getcharlistofatomname [] = []
  | getcharlistofatomname (x::xs) = if isAtomChar x then x::(getcharlistofatomname xs) else [];

fun removeatomchars [] = []
  | removeatomchars (x::xs) = if isAtomChar x then removeatomchars xs else x::xs;

fun getcharlistofvarname []=[]
    |getcharlistofvarname (x::xs) = if isIdChar x then x::(getcharlistofvarname xs) else [];
fun getcharlistofnum []=[]
    |getcharlistofnum (x::xs) = if Char.isDigit x then x::(getcharlistofnum xs) else [];
fun removenumchars [] =[] 
    | removenumchars (x::xs)= if Char.isDigit x then removenumchars xs else x::xs ;
fun removevarchars []=[]
    | removevarchars (x::xs) =if isIdChar x then removevarchars xs else x::xs ;
fun getQuotedAtomChars [] = raise ParseError "unclosed quote"
  | getQuotedAtomChars (#"'" :: #"'" :: rest) = #"'" :: getQuotedAtomChars rest 
  | getQuotedAtomChars (#"'" :: rest) = []  
  | getQuotedAtomChars (x :: rest) = x :: getQuotedAtomChars rest

fun removeQuotedAtomChars [] = raise ParseError "unclosed quote"
  | removeQuotedAtomChars (#"'" :: #"'" :: rest) = removeQuotedAtomChars rest 
  | removeQuotedAtomChars (#"'" :: rest) = rest  
  | removeQuotedAtomChars (x :: rest) = removeQuotedAtomChars rest
fun tokenizeList [] :token list =[]
    | tokenizeList (#" " :: rest) = tokenizeList rest
    | tokenizeList (#"." :: rest) = Dot:: tokenizeList rest
    | tokenizeList (#"," :: rest) = Comma::tokenizeList rest
    | tokenizeList (#"(" :: rest) = LParen::tokenizeList rest
    | tokenizeList (#")" :: rest) = RParen::tokenizeList rest
    | tokenizeList (#"|" :: rest) = Bar::tokenizeList rest
    | tokenizeList (#"]" :: rest) = RBracket::tokenizeList rest
    | tokenizeList (#"[" :: rest) = LBracket::tokenizeList rest
    | tokenizeList (#";" :: rest) = Or::tokenizeList rest
    | tokenizeList (#":" :: #"-" :: rest) = ColonDash::tokenizeList rest
    | tokenizeList (#"?" :: #"-" :: rest) = Query::tokenizeList rest
    | tokenizeList (#"\\" :: #"+" :: rest) = Negation::tokenizeList rest
    | tokenizeList (#"t" :: #"r" :: #"u" :: #"e" :: c ::rest) =if isIdChar c then 
    TokAtom(String.implode(#"t" :: #"r" :: #"u" :: #"e" ::(getcharlistofvarname (c::rest) )))::tokenizeList (removevarchars (c::rest))
    else True::tokenizeList (c::rest)
    | tokenizeList (#"f" :: #"a" :: #"l" :: #"s" :: #"e" :: c :: rest) =
    if isIdChar c then 
    TokAtom(String.implode(#"f" :: #"a" :: #"l" :: #"s" :: #"e" ::(getcharlistofvarname (c::rest))) )::tokenizeList (removevarchars (c::rest))
    else False::tokenizeList (c::rest)
    | tokenizeList (#"t" :: #"r" :: #"u" :: #"e" ::rest) =True::tokenizeList rest
    | tokenizeList (#"f" :: #"a" :: #"l" :: #"s" :: #"e" ::rest) =False::tokenizeList rest
    | tokenizeList (#"\n" :: rest) = tokenizeList rest
    | tokenizeList (#"\t" :: rest) = tokenizeList rest
    | tokenizeList (#"_"  ::c:: rest) = if isIdChar c then 
    TokVar(String.implode(#"_" ::(getcharlistofvarname (c::rest))) )::tokenizeList (removevarchars (c::rest)) 
    else TokVar(freshAnon ())::tokenizeList (c::rest)
    | tokenizeList [#"_"] = [TokVar(freshAnon())]
    | tokenizeList (#"\"" :: rest) = 
    TokString(String.implode(getStringChars rest)) :: tokenizeList (removeStringChars rest)

    | tokenizeList (#"'" :: rest) = 
    TokAtom(String.implode(getQuotedAtomChars rest)) :: tokenizeList (removeQuotedAtomChars rest)
    | tokenizeList (c::rest) = if Char.isUpper c then TokVar(String.implode(c ::(getcharlistofvarname rest)) )::tokenizeList (removevarchars rest) 
    else if Char.isLower c then TokAtom(String.implode(c ::(getcharlistofatomname rest) ))::tokenizeList (removeatomchars rest)
    else if Char.isDigit c then TokNum(String.implode(c::(getcharlistofnum rest)))::tokenizeList (removenumchars rest)
    else if c = #"+" then
        TokAtom(String.implode(c::(getcharlistofatomname rest)))::tokenizeList (removeatomchars rest)
    else raise ParseError "unknown token"
    
    fun tokenize (s : string) : token list = tokenizeList(String.explode s)
 
    (* implenent *)
;
(* --- Parser --- *)
(*
It is HIGHLY recommended to implement helper functions for parsing terms, clauses, etc.


i know!
*)

fun getfirstelement [] =NONE
    | getfirstelement(x::xs)=SOME x
fun getUntilDot [] = raise ParseError "missing dot"
  | getUntilDot (Dot :: rest) = []
  | getUntilDot (tok :: rest) = tok::(getUntilDot rest);
fun getparens tokens =
    let
        fun helper _ [] = raise ParseError "missing RParen"
          | helper 0 (RParen :: rest) = []
          | helper depth (LParen :: rest) = LParen :: helper (depth + 1) rest
          | helper depth (RParen :: rest) = RParen :: helper (depth - 1) rest
          | helper depth (tok :: rest) = tok :: helper depth rest
    in
        helper 0 tokens
    end

fun removeparens tokens =
    let
        fun helper _ [] = raise ParseError "missing RParen"
          | helper 0 (RParen :: rest) = rest
          | helper depth (LParen :: rest) = helper (depth + 1) rest
          | helper depth (RParen :: rest) = helper (depth - 1) rest
          | helper depth (tok :: rest) = helper depth rest
    in
        helper 0 tokens
    end
fun removefirstclause [] = raise ParseError "missing dot"
    | removefirstclause (Dot :: rest) =rest
    | removefirstclause (tok :: rest) = removefirstclause rest;
fun getuntilcomma [] = []
    | getuntilcomma(Comma::rest) = []
    | getuntilcomma (Or :: rest) = []
    | getuntilcomma(tok::rest)= tok::(getuntilcomma rest);
fun removeuntilcomma [] = []
    | removeuntilcomma(Comma::rest) = rest
    | removeuntilcomma (Or :: rest) = Or :: rest
    | removeuntilcomma(tok::rest) = removeuntilcomma(rest);
fun getbracks tokens =
    let
        fun helper _ [] = raise ParseError "missing RBracket"
          | helper 0 (RBracket :: rest) = ([], NONE)
          | helper 0 (Bar :: rest) = 
              let val tail = getUntilRBracket 0 rest
              in ([], SOME tail)
              end
          | helper depth (LBracket :: rest) = 
              let val (befori, tail) = helper (depth + 1) rest
              in (LBracket :: befori, tail)
              end
          | helper depth (RBracket :: rest) = 
              let val (befori, tail) = helper (depth - 1) rest
              in (RBracket :: befori, tail)
              end
          | helper depth (tok :: rest) =
              let val (befori, tail) = helper depth rest
              in (tok :: befori, tail)
              end
        
        and getUntilRBracket _ [] = raise ParseError "missing RBracket"
          | getUntilRBracket 0 (RBracket :: rest) = []
          | getUntilRBracket depth (LBracket :: rest) = 
              LBracket :: getUntilRBracket (depth + 1) rest
          | getUntilRBracket depth (RBracket :: rest) = 
              RBracket :: getUntilRBracket (depth - 1) rest
          | getUntilRBracket depth (tok :: rest) = 
              tok :: getUntilRBracket depth rest
    in
        helper 0 tokens
    end

fun removebracks tokens =
    let
        fun helper _ [] = raise ParseError "missing RBracket"
          | helper 0 (RBracket :: rest) = rest
          | helper depth (LBracket :: rest) = helper (depth + 1) rest
          | helper depth (RBracket :: rest) = helper (depth - 1) rest
          | helper depth (tok :: rest) = helper depth rest
    in
        helper 0 tokens
    end
fun ParsePars [] = []
    | ParsePars (True :: Comma :: rest) = Const "true" :: ParsePars rest
    | ParsePars (False :: Comma :: rest) = Const "false" :: ParsePars rest
    | ParsePars (TokAtom s :: Comma :: rest) = Const s :: ParsePars rest
    | ParsePars (TokVar s :: Comma :: rest) = Var s :: ParsePars rest
    | ParsePars (TokString s :: Comma :: rest) = Const s :: ParsePars rest
    | ParsePars (TokNum s :: Comma :: rest) = Const s :: ParsePars rest
    (*nothing like a good ol' recursion in the morning, with a coffee and a treat. good luck checking my spaghetti monstrosity Inbar/Maroon/whoever is reading this, you're gonna need it ;-]*)
    | ParsePars (True :: LParen :: rest) = raise ParseError "Inbar said so"
    | ParsePars (False :: LParen :: rest) = raise ParseError "Inbar said so"
    | ParsePars (TokAtom s :: LParen :: rest) =
        let
            val innerargs = getparens rest
            val afterparen = removeparens rest
        in
            if afterparen = [] 
            then [Compound(s, ParsePars innerargs)]
            else if hd afterparen = Comma 
            then Compound(s, ParsePars innerargs) :: ParsePars (tl afterparen)
            else raise ParseError "expected comma after compound"
      end
    | ParsePars (LBracket :: rest) =
        let
            val (uptobar, afterbar) = getbracks rest
            val afterbracket = removebracks rest
            val elements = parselist uptobar
            val tail = case afterbar of
                         NONE => NONE
                       | SOME toks => SOME (parseTerm toks)
            val thisList = List(elements, tail)
        in
            if afterbracket = [] 
            then [thisList]
            else if hd afterbracket = Comma 
            then thisList :: ParsePars (tl afterbracket)
            else raise ParseError "expected comma after list"
        end
    | ParsePars [True] = [Const "true"]
    | ParsePars [False] = [Const "false"]
    | ParsePars [TokAtom s] = [Const s]
    | ParsePars [TokVar s] = [Var s]
    | ParsePars [TokString s] = [Const s]
    | ParsePars [TokNum s] = [Const s]
    | ParsePars _ = raise ParseError "invalid argument"
and parseTerm [] = raise ParseError "expected term"
    | parseTerm [True] = Const "true"
    | parseTerm [False] = Const "false"
    | parseTerm [TokAtom s] = Const s
    | parseTerm [TokVar s] = Var s
    | parseTerm [TokString s] = Const s
    | parseTerm [TokNum s] = Const s
    | parseTerm (TokAtom s :: LParen :: rest) =
        let
            val args = getparens rest
        in
            Compound(s, ParsePars args)
        end
    | parseTerm (LBracket :: rest) =
        let
            val (uptobar, afterbar) = getbracks rest
            val elements = parselist uptobar
            val tail = case afterbar of
                        NONE => NONE
                       |SOME toks => SOME (parseTerm toks)
        in
            List(elements, tail)
        end
    | parseTerm (True :: _) = raise ParseError "unexpected tokens after true"
    | parseTerm (False :: _) = raise ParseError "unexpected tokens after false"
    | parseTerm (TokAtom _ :: _) = raise ParseError "unexpected tokens after atom"
    | parseTerm (TokVar _ :: _) = raise ParseError "unexpected tokens after var"
    | parseTerm (TokNum _ :: _ ) = raise ParseError "unexpected num after var"
    | parseTerm (TokString _ :: _ ) = raise ParseError "unexpected string after var"
    | parseTerm _ = raise ParseError "invalid term"
and parselist [] = []
  (* boy, i sure do love having two nearly (nearly?) identical functions that both still ended up being made, simply because i wanted calling them to be different! is it useless? probably , but then again so is the fact we got 3 datatypes that are being handled in the exact same way. whataboutism and sunk-cost might be fallacies,but i digress. if you found yourself reading this note , please message to me on whatsapp the hour you read it. have a good day!   *)
    | parselist (True :: Comma :: rest) = Const "true" :: parselist rest
    | parselist (False :: Comma :: rest) = Const "false" :: parselist rest
    | parselist (TokAtom s :: Comma :: rest) = Const s :: parselist rest
    | parselist (TokVar s :: Comma :: rest) = Var s :: parselist rest
    | parselist (TokString s :: Comma :: rest) = Const s :: parselist rest
    | parselist (TokNum s :: Comma :: rest) = Const s :: parselist rest
    | parselist (True :: LParen :: rest) =
        let
            val innerargs = getparens rest
            val afterparen = removeparens rest
        in
        if afterparen = []
        then [Compound("true", ParsePars innerargs)]
        else if hd afterparen = Comma
        then Compound("true", ParsePars innerargs) :: parselist (tl afterparen)
        else raise ParseError "expected comma after compound"
    end
    | parselist (False :: LParen :: rest) =
        let
            val innerargs = getparens rest
            val afterparen = removeparens rest
        in
            if afterparen = []
            then [Compound("false", ParsePars innerargs)]
            else if hd afterparen = Comma
            then Compound("false", ParsePars innerargs) :: parselist (tl afterparen)
            else raise ParseError "expected comma after compound"
        end
    | parselist (LBracket :: rest) =
        let
            val (uptobar, afterbar) = getbracks rest
            val afterbracket = removebracks rest
            val elements = parselist uptobar
            val tail = case afterbar of
                        NONE => NONE
                        |SOME toks => SOME (parseTerm toks)
            val thisList = List(elements, tail)
        in
            if afterbracket = [] 
            then [thisList]
            else if hd afterbracket = Comma 
            then thisList :: parselist (tl afterbracket)
            else raise ParseError "expected comma after list"
      end
    | parselist (Negation :: rest) =
        let
          val goalTokens = getuntilcomma rest
          val afterGoal = removeuntilcomma rest
          val goal = parseTerm goalTokens
          val negTerm = Compound("\\+", [goal])
        in
          if afterGoal = [] then [negTerm]
          else negTerm :: parselist afterGoal
        end
    | parselist (TokAtom s :: Or :: rest) =
        let
          val leftTerm = Const s
          val rightTerms = parselist rest
        in
          case rightTerms of
              [] => raise ParseError "expected term after ;"
            | (r :: rs) => Compound(";", [leftTerm, r]) :: rs
        end
    | parselist (TokAtom s :: LParen :: rest) =
        let
          val innerargs = getparens rest
          val afterparen = removeparens rest
          val thisTerm = Compound(s, parselist innerargs)
        in
          case afterparen of
              [] => [thisTerm]
            | (Comma :: rest') => thisTerm :: parselist rest'
            | (Or :: rest') =>
                let val rightTerms = parselist rest'
                in case rightTerms of
                       [] => raise ParseError "expected term after ;"
                     | (r :: rs) => Compound(";", [thisTerm, r]) :: rs
                end
            | _ => raise ParseError "expected comma or semicolon"
        end
    | parselist [True] = [Const "true"]
    | parselist [False] = [Const "false"]
    | parselist [TokAtom s] = [Const s]
    | parselist [TokVar s] = [Var s]
    | parselist [TokString s] = [Const s]
    | parselist [TokNum s] = [Const s]
    | parselist _ = raise ParseError "invalid term in list"
    
fun ParseRule tokens = parselist tokens; 
fun parseQuery tokens = parselist tokens;
(*i think i learned from my mistakes in ParsePars, or did i? *)

fun parseClause [] = raise ParseError "empty input"
    | parseClause (Query :: rest) =  
        let 
            val firstclause = getUntilDot rest 
            val xs = removefirstclause rest
        in
            (QueryClause(parseQuery firstclause), xs)
        end
    | parseClause (True :: Dot :: rest) = (Fact(Const "true"), rest)
    | parseClause (False :: Dot :: rest) = (Fact(Const "false"), rest)
    | parseClause (TokAtom s :: Dot :: rest) = (Fact(Const s), rest)
    | parseClause (TokVar s :: Dot :: rest) = (Fact(Var s), rest)
    | parseClause (TokString s :: Dot :: rest) = (Fact(Const s), rest)
    | parseClause (TokNum s :: Dot :: rest) = (Fact(Const s), rest)
    | parseClause (TokAtom s :: ColonDash :: rest) =
    let
        val firstclause = getUntilDot rest
        val xs = removefirstclause rest
    in
        (Rule(Const s, ParseRule firstclause), xs)
    end
    | parseClause (TokAtom s :: LParen :: rest) = 
        let 
            val firstclause = getUntilDot rest
            val startingpars = getparens firstclause
            val restofpredicate = removeparens firstclause
            val xs = removefirstclause rest
        in 
            if restofpredicate = [] then 
                (Fact(Compound(s, ParsePars startingpars)), xs)
            else if hd restofpredicate = ColonDash then
                (Rule(Compound(s, ParsePars startingpars), ParseRule (tl restofpredicate)), xs)
            else 
                raise ParseError "expected :- or dot after head"
        end
    | parseClause (LBracket :: rest) =
        let 
            val (uptobar, afterbar) = getbracks rest
            val restoflist = removebracks rest
            val tail = case afterbar of
                NONE => NONE
              | SOME toks => SOME (parseTerm toks)
        in 
            if restoflist = [] then 
                raise ParseError "missing dot"
            else if hd restoflist = Dot then
                (Fact(List(parselist uptobar, tail)), tl restoflist)
            else 
                raise ParseError "expected dot after list"
        end
    | parseClause (True :: LParen :: rest) =
        let
            val firstclause = getUntilDot rest
            val innerargs = getparens firstclause
            val afterparen = removeparens firstclause
            val xs = removefirstclause rest
        in
            if afterparen = [] then
                (Fact(Compound("true", ParsePars innerargs)), xs)
            else if hd afterparen = ColonDash then
                (Rule(Compound("true", ParsePars innerargs), ParseRule (tl afterparen)), xs)
            else
                raise ParseError "expected :- or dot"
        end
    | parseClause (False :: LParen :: rest) =
        let
            val firstclause = getUntilDot rest
            val innerargs = getparens firstclause
            val afterparen = removeparens firstclause
            val xs = removefirstclause rest
        in
            if afterparen = [] then
                (Fact(Compound("false", ParsePars innerargs)), xs)
            else if hd afterparen = ColonDash then
                (Rule(Compound("false", ParsePars innerargs), ParseRule (tl afterparen)), xs)
            else
                raise ParseError "expected :- or dot"
        end
    | parseClause _ = raise ParseError "invalid clause"

    (* implement *)

(* --- Unification Algorithm --- *)

(* a dictionary of substitutions *)
type substitution = (string * term) list

fun getsub subst (Var x) = 
        (case List.find (fn (v, _) => v = x) subst of
        NONE => Var x
        | SOME (_, t) => getsub subst t)
    | getsub subst (Const c) = Const c
    | getsub subst (Compound(n, args)) = Compound(n, map (getsub subst) args)
    | getsub subst (List(elements, tail)) = 
    List(map (getsub subst) elements, Option.map (getsub subst) tail)
fun occursIn x (Var y) = (x = y)
    | occursIn x (Const _) = false
    | occursIn x (Compound(_, args)) = List.exists (occursIn x) args
    | occursIn x (List(elems, NONE)) = List.exists (occursIn x) elems
    | occursIn x (List(elems, SOME tail)) = 
      List.exists (occursIn x) elems orelse occursIn x tail
fun unify (Const t1,Const t2, subst) =if t1 = t2 then SOME subst else NONE
    | unify (Var t1, t2,subst)=
        let
            val t' = getsub subst (Var t1)
            val d' =getsub subst ( t2)
        in
            case t' of
            Var v' => if occursIn v' d'
            then NONE
            else SOME ((v', d') :: subst)
            | _ => unify (t', d', subst) 
        end
    | unify  (t, Var x,subst) = unify (Var x, t,subst)

    | unify(Compound(n1,args1),Compound(n2,args2),subst) = 
        let 
            val uniargs = unifylist(args1,args2,subst)
        in
            if n1 = n2 then uniargs else NONE
        end
    | unify(List(xs,NONE),List(ys,NONE),subst) = unifylist(xs,ys,subst)
    | unify(List(xs,SOME x),List(ys,NONE),subst)=
    if length xs <= length ys
    then 
        let
            val prefix = List.take (ys, length xs)
            val suffix = List.drop (ys, length xs)
        in
            case unifylist (xs, prefix, subst) of
                NONE => NONE
              | SOME subst' => unify (x, List(suffix, NONE), subst')
        end
    else NONE
    | unify(List(ys,NONE),List(xs,SOME x),subst)=unify(List(xs,SOME x),List(ys,NONE),subst)
    | unify (List(e1, SOME t1), List(e2, SOME t2), subst) =
        let
            val minLen = Int.min (length e1, length e2)
            val prefix1 = List.take (e1, minLen)
            val prefix2 = List.take (e2, minLen)
            val suffix1 = List.drop (e1, minLen)
            val suffix2 = List.drop (e2, minLen)
        in
            case unifylist (prefix1, prefix2, subst) of
                NONE => NONE
              | SOME subst' =>
                  let
                      val newTail1 = if null suffix1 then t1 else List(suffix1, SOME t1)
                      val newTail2 = if null suffix2 then t2 else List(suffix2, SOME t2)
                  in
                      unify (newTail1, newTail2, subst')
                  end
        end
    | unify (_, _, _) = NONE
        
and unifylist ([],[],subst)=SOME subst
    |unifylist([],xs,subst)=NONE
    |unifylist(xs,[],subst)=NONE
    | unifylist (x::xs, y::ys, subst) =
        (case unify (x, y, subst) of
            SOME subst' => unifylist (xs, ys, subst')
          | NONE => NONE)


    
    (* implement *)

(* --- solver --- *)
val varCounter = ref 0;
val mapping = ref [] : (string * string) list ref
fun freshVar () =
    let
        val n = !varCounter
        val _ = varCounter := n + 1
    in
        "_V" ^ Int.toString n
    end

fun createnewname oldname  =
    case List.find (fn (old, _) => old = oldname) (!mapping) of
            SOME (_, newName) => newName
          | NONE =>
              let
                  val newName = freshVar ()
                  val _ = mapping := (oldname, newName) :: (!mapping)
                  in
                      newName
                  end
fun renameTerm  (Var x) =(Var (createnewname x )) 
    |renameTerm  (Const x)=Const x
    |renameTerm  (Compound (x,ist)) = Compound (x , map renameTerm  ist)
    |renameTerm  (List(ist,NONE))= List(map renameTerm  ist,NONE)
    |renameTerm  (List(ist, SOME tail)) =List(map renameTerm ist , SOME (renameTerm  tail)  )
and renameClause SantaClause =
(*get it? because it's santa claus, and claus sounds the same as clause? i invented comedy btw*)
        case SantaClause of Fact t => Fact(renameTerm t)
            | Rule (t,tlist) => Rule(renameTerm t,map renameTerm tlist)
            | QueryClause(tlist) => QueryClause(map renameTerm tlist)


fun tryclause originaldb [] que rest subset = NONE
    | tryclause originaldb (clause::db) que rest subset = 
        let 
            val _ = mapping := []
            val renamed = renameClause clause
        in 
            case renamed of 
                Fact term =>
                    (case unify (que, term, subset) of 
                        NONE => tryclause originaldb db que rest subset
                      | SOME subst' => 
                          (case solvewithsubsetsaves originaldb rest subst' of
                              NONE => tryclause originaldb db que rest subset
                            | SOME subst'' => SOME subst''))
              | Rule (term, tlist) => 
                    (case unify (que, term, subset) of 
                        NONE => tryclause originaldb db que rest subset
                      | SOME subst' => 
                          (case solvewithsubsetsaves originaldb (tlist @ rest) subst' of
                              NONE => tryclause originaldb db que rest subset
                            | SOME subst'' => SOME subst''))
              | _ => tryclause originaldb db que rest subset
        end

and solvewithsubsetsaves db [] subset = SOME subset
    | solvewithsubsetsaves db (Const "true"::rest) subset = 
        solvewithsubsetsaves db rest subset
    | solvewithsubsetsaves db (Const "false"::rest) subset = NONE
    | solvewithsubsetsaves db ((Compound(";", [a, b])) :: rest) subset =
      (case solvewithsubsetsaves db (a :: rest) subset of
           SOME finalSubst => SOME finalSubst  
            | NONE => solvewithsubsetsaves db (b :: rest) subset)
    | solvewithsubsetsaves db ((Compound("\\+", [a]))::rest) subset =
      (case solvewithsubsetsaves db [a] subset of
           SOME finalSubst => NONE
            | NONE => solvewithsubsetsaves db rest subset)
    | solvewithsubsetsaves db (t::rest) subset = 
      tryclause db db t rest subset

fun solve db query = 
    case solvewithsubsetsaves db query [] of
        SOME _ => true
      | NONE => false

    
    (*good luck! *)