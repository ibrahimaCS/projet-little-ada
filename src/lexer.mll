(* lexer.mll -- analyseur lexical Little Ada *)

{
    open Parser
    open Ast

    exception Lexical_error of string
    let lex_err m = raise (Lexical_error m)

    (* Table des mots-clés *)
    let kw_tbl = Hashtbl.create 64
    let () =
        List.iter (fun (k, v) -> Hashtbl.add kw_tbl k v) [
            "abs",ABS; "and",AND; "begin",BEGIN; "case",CASE; "constant",CONSTANT;
            "else",ELSE; "elsif",ELSIF; "end",END; "exit",EXIT; "for",FOR;
            "function",FUNCTION; "goto",GOTO; "if",IF; "in",IN; "is",IS;
            "loop",LOOP; "mod",MOD; "not",NOT; "null",NULL; "or",OR;
            "others",OTHERS; "out",OUT; "procedure",PROCEDURE; "range",RANGE;
            "rem",REM; "renames",RENAMES; "return",RETURN; "reverse",REVERSE;
            "subtype",SUBTYPE; "then",THEN; "type",TYPE; "when",WHEN;
            "while",WHILE; "xor",XOR
        ]

    (* Enlève les '_' d'une chaîne *)
    let no_us s =
        let b = Buffer.create (String.length s) in
        String.iter (fun c -> if c <> '_' then Buffer.add_char b c) s;
        Buffer.contents b
    
    (* Valeur d'un chiffre hex, -1 sinon *)
    let dv c =
        if c >= '0' && c <= '9' then Char.code c - Char.code '0'
        else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
        else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
        else -1

    (* Constante décimale *)
    let parse_dec raw =
        let s = no_us raw in
        if String.contains s '.' then Double(float_of_string s)
        else
            let v = float_of_string s in
            if Float.is_integer v  then Entier(int_of_float v)
            else Double(v)

    (* Constante avec base : b # mantisse [.frac] # [E±exp] *)
    let parse_based raw =
        let i1 = String.index raw '#' in
        let i2 = String.index_from raw (i1+1) '#' in
        let base = int_of_string (no_us (String.sub raw 0 i1)) in
        if base < 2 || base > 16 then lex_err "base hors de [2..16]";
        let bf = float_of_int base in
        let mant = String.sub raw (i1+1) (i2 - i1 - 1) in
        let ip, fp =
            try
                let p = String.index mant '.' in
                String.sub mant 0 p,
                String.sub mant (p+1) (String.length mant - p - 1)
            with Not_found -> mant, ""
        in
        let expo =
            if i2 = String.length raw - 1 then 0
            else int_of_string
                (no_us (String.sub raw (i2 + 2) (String.length raw - i2 - 2)))
        in

        (* Partie entière : Horner *)
        let rec parse_int idx acc =
        if idx >= String.length ip then acc
        else
            let c = String.get ip idx in
            if c = '_' then parse_int (idx + 1) acc
            else begin
                let d = dv c in
                if d < 0 || d >= base then lex_err "Chiffre hors base";
                let acc' = acc *. bf +. float_of_int d in
                parse_int (idx + 1) acc'
            end
        in
        (* Partie fractionnaire : division par la base à chaque chiffre *)
        let rec parse_frac idx acc scale =
            if idx >= String.length fp then acc
            else
                let c = String.get fp idx in
                if c = '_' then parse_frac (idx + 1) acc scale
                else begin
                    let d = dv c in
                    if d < 0 || d >= base then lex_err "chiffre hors base";
                    let scale' = scale /. bf in
                    let acc' = acc +. float_of_int d *. scale' in
                    parse_frac (idx + 1) acc' scale'
                end
        in
        let int_val = parse_int 0 0.0 in
        let base_val = parse_frac 0 int_val 1.0 in
        let value = base_val *. (bf ** float_of_int expo) in
        if fp = "" && expo >= 0 && Float.is_integer value
        then Entier(int_of_float value)
        else Double(value)

    (* Buffer partagé pour les chaînes littérales *)
    let str_buf = Buffer.create 128
}

let letter = ['a'-'z' 'A'-'Z']
let digit  = ['0'-'9']
let hex    = ['0'-'9' 'a'-'f' 'A'-'F']
let ident  = letter (letter | digit | '_')*
let nb = digit (digit | ('_' digit))*
let hb = hex (hex | ('_' hex))*
let dec_c = nb ('.' nb)? (['e' 'E'] ['+' '-']? nb)?
let base_c = nb '#' hb ('.' hb)? '#' (['e' 'E'] ['+' '-']? nb)?


rule token = parse
    | '\n'    { Lexing.new_line lexbuf; token lexbuf }
    | [' ' '\t' '\r']+  { token lexbuf }  (*#########ne faudrait il pas avoir \n à part comme ça on pourrat faire 
                                                    {Lexing.new_line lexbuf; token lexbuf}#############*)
    | "--" [^ '\n']*  { token lexbuf }

    | dec_c as s { CONST (parse_dec s) }
    | base_c as s { CONST (parse_based s) }
    | '"' { Buffer.clear str_buf;
            string lexbuf;
            let v = Buffer.contents str_buf in
            CONST (Chaine(v)) }

    (* Constantes mal formées *)
    | digit (digit | '_')* '_'  { lex_err "constante finissant par _" }
    | digit (digit | '_')* "__" (digit | '_')*   { lex_err "double underscore dans une constante" }
    | nb '.' '_'   { lex_err "underscore après le point décimal" }
    | nb ['e' 'E'] ['+' '-']? nb '.' { lex_err "point décimal après l'exposant" }

    (* Identifiants mal formés *)
    | ident '_' { lex_err "identifiant finissant par _" }
    | ident "__" (letter|digit|'_')*  { lex_err "double underscore dans un identifiant" }
    | '_' letter (letter|digit|'_')* { lex_err "identifiant commençant par _" }

    (* Identifiant ou mot-clé *)
    | ident as s { let l = String.lowercase_ascii s in
                try Hashtbl.find kw_tbl l with Not_found -> IDENT(l)}

    (* Opérateurs et ponctuation *)
    | "**"  { POWER }
    | ":="  { ASSIGN }
    | "=>"  { ARROW }
    | ".."  { DOTDOT }
    | "<<"  { LLABEL }
    | ">>"  { RLABEL }
    | "/="  { NEQ }
    | "<="  { LTE }
    | ">="  { GTE }
    | '+'   { PLUS }
    | '-'   { MINUS }
    | '*'   { TIMES }
    | '/'   { SLASH }
    | '='   { EQ }
    | '<'   { LT }
    | '>'   { GT }
    | '('   { LPAREN }
    | ')'   { RPAREN }
    | ','   { COMMA }
    | ';'   { SEMI }
    | ':'   { COLON }
    | '.'   { DOT }
    | '|'   { PIPE }

    | eof     { EOF }
    | _ as c  { lex_err (Printf.sprintf "caractère inattendu '%c'" c) }

(* Règle secondaire : lit le contenu d'une chaîne littérale *)
and string = parse
    | "\"\"" { Buffer.add_char str_buf '"'; string lexbuf }
    | '"'  { () }
    | '\n' { lex_err "retour à la ligne dans une chaîne" }
    | eof  { lex_err "chaîne non terminée" }
    | _ as c  { Buffer.add_char str_buf c; string lexbuf }

