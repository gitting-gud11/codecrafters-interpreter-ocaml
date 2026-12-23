type token_type =
  | LEFT_PAREN
  | RIGHT_PAREN
  | LEFT_BRACE
  | RIGHT_BRACE
  | COMMA
  | DOT
  | MINUS
  | PLUS
  | SEMICOLON
  | SLASH
  | STAR
  (*One or two character tokens*)
  | BANG
  | BANG_EQUAL
  | EQUAL
  | EQUAL_EQUAL
  | GREATER
  | GREATER_EQUAL
  | LESS
  | LESS_EQUAL
  (*Literals*)
  | IDENTIFIER
  | STRING
  | NUMBER
  (*Keywords*)
  | AND
  | CLASS
  | ELSE
  | FALSE
  | FUN
  | FOR
  | IF
  | NIL
  | OR
  | PRINT
  | RETURN
  | SUPER
  | THIS
  | TRUE
  | VAR
  | WHILE
  | EOF

type number = Integer of int | Decimal of float
type literal = String of string | Number of number | Nil

type token = {
  variant : token_type;
  lexeme : string;
  literal : literal;
  line : int;
}

let token_type_to_string lox_token_type =
  match lox_token_type with
  | LEFT_PAREN -> "LEFT PAREN"
  | RIGHT_PAREN -> "RIGHT PAREN"
  | LEFT_BRACE -> "LEFT BRACE"
  | RIGHT_BRACE -> "RIGHT BRACE"
  | COMMA -> "COMMA"
  | DOT -> "DOT"
  | MINUS -> "MINUS"
  | PLUS -> "PLUS"
  | SEMICOLON -> "SEMICOLON"
  | SLASH -> "SLASH"
  | STAR -> "STAR"
  (*One or two character tokens*)
  | BANG -> "BANG"
  | BANG_EQUAL -> "BANG EQUAL"
  | EQUAL -> "EQUAL"
  | EQUAL_EQUAL -> "EQUAL EQUAL"
  | GREATER -> "GREATER"
  | GREATER_EQUAL -> "GREATER EQUAL"
  | LESS -> "LESS"
  | LESS_EQUAL -> "LESS EQUAL"
  (*Literals*)
  | IDENTIFIER -> "IDENTIFIER"
  | STRING -> "STRING"
  | NUMBER -> "NUMBER"
  (*Keywords*)
  | AND -> "AND"
  | CLASS -> "CLASS"
  | ELSE -> "ELSE"
  | FALSE -> "FALSE"
  | FUN -> "FUN"
  | FOR -> "FOR"
  | IF -> "IF"
  | NIL -> "NIL"
  | OR -> "OR"
  | PRINT -> "PRINT"
  | RETURN -> "RETURN"
  | SUPER -> "SUPER"
  | THIS -> "THIS"
  | TRUE -> "TRUE"
  | VAR -> "VAR"
  | WHILE -> "WHILE"
  | EOF -> "EOF"

let number_to_string num =
  match num with Integer i -> string_of_int i | Decimal d -> string_of_float d

let literal_to_string lox_literal =
  match lox_literal with
  | String s -> s
  | Number n -> number_to_string n
  | Nil -> "null"

let token_to_string lox_token =
  token_type_to_string lox_token.variant
  ^ " " ^ lox_token.lexeme ^ " "
  ^ literal_to_string lox_token.literal

(*Can probably define a module here*)

let rec run_repl () =
  Printf.printf ">";
  let line = read_line () in
  if String.is_empty line then exit 0
  else (
    print_string line;
    print_newline ();
    run_repl ())

(*Textbook demonstration is quite imperative in style*)
(*Think about modularity later for now leave everything in one file*)
(*Code snippet refers to hadError=false in report this uses state*)
(* let error (line,message) = report(line,"",message)

let report (line,where,message) =
  Printf.eprintf ("[line "^ line^ " ] Error "^where^": "^message) *)

let () =
  if Array.length Sys.argv = 1 then run_repl ();

  if Array.length Sys.argv < 3 then (
    Printf.eprintf "Usage: ./your_program.sh tokenize <filename>\n";
    exit 1);

  let command = Sys.argv.(1) in
  let filename = Sys.argv.(2) in

  if command <> "tokenize" then (
    Printf.eprintf "Unknown command: %s\n" command;
    exit 1);

  let file_contents = In_channel.with_open_text filename In_channel.input_all in

  (* You can use print statements as follows for debugging, they'll be visible when running tests. *)
  Printf.eprintf "Logs from your program will appear here!\n";

  (*Assumption that command is tokenize at this point*)
  if String.length file_contents > 0 then
    (* Implement & use your scanner here *)
    failwith "Scanner not implemented"
  else
    (* TODO: Uncomment the code below to pass the first stage *)
    print_endline "EOF  null";
  (* Placeholder, replace this line when implementing the scanner *)
  ()
