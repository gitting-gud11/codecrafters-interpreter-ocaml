module StringMap = Map.Make (String)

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

let create_token (variant, lexeme, literal, line) =
  { variant; lexeme; literal; line }

let token_type_to_string lox_token_type =
  match lox_token_type with
  | LEFT_PAREN -> "LEFT_PAREN"
  | RIGHT_PAREN -> "RIGHT_PAREN"
  | LEFT_BRACE -> "LEFT_BRACE"
  | RIGHT_BRACE -> "RIGHT_BRACE"
  | COMMA -> "COMMA"
  | DOT -> "DOT"
  | MINUS -> "MINUS"
  | PLUS -> "PLUS"
  | SEMICOLON -> "SEMICOLON"
  | SLASH -> "SLASH"
  | STAR -> "STAR"
  (*One or two character tokens*)
  | BANG -> "BANG"
  | BANG_EQUAL -> "BANG_EQUAL"
  | EQUAL -> "EQUAL"
  | EQUAL_EQUAL -> "EQUAL_EQUAL"
  | GREATER -> "GREATER"
  | GREATER_EQUAL -> "GREATER_EQUAL"
  | LESS -> "LESS"
  | LESS_EQUAL -> "LESS_EQUAL"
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

module Tokenizer = struct
  let reserved_pairs =
    [
      ("and", AND);
      ("class", CLASS);
      ("else", ELSE);
      ("false", FALSE);
      ("for", FOR);
      ("fun", FUN);
      ("if", IF);
      ("nil", NIL);
      ("or", OR);
      ("print", PRINT);
      ("return", RETURN);
      ("super", SUPER);
      ("this", THIS);
      ("true", TRUE);
      ("var", VAR);
      ("while", WHILE);
    ]

  let reserved_keywords = StringMap.of_list reserved_pairs

  type lexed_program = { program_tokens : token list; well_formed : bool }

  (*Might be able to get rid of the start field*)
  type state = {
    mutable start : int;
    mutable current : int;
    mutable line : int;
    program : string;
    mutable well_formed : bool;
  }

  let report (line, where, message) =
    prerr_endline ("[line " ^ line ^ "] Error" ^ where ^ ": " ^ message)

  let error (line, message) = report (line, "", message)

  (*can advance and match*)
  let can_match (program, idx, m) =
    if idx < String.length program then String.get program idx = m else false

  let rec find_end_of_comment (program, index) =
    if index >= String.length program || String.get program index = '\n' then
      index
    else find_end_of_comment (program, index + 1)

  let scan_string_literal (program, line, init_position) =
    let start_position = init_position in
    let rec scan_string_literal_helper (pm, l, pos) =
      if pos >= String.length pm then (None, l, pos)
      else
        match String.get pm pos with
        | '"' ->
            ( Some (String.sub pm start_position (pos - start_position)),
              l,
              pos + 1 )
        | '\n' -> scan_string_literal_helper (pm, l + 1, pos + 1)
        | _ -> scan_string_literal_helper (pm, l, pos + 1)
    in
    scan_string_literal_helper (program, line, init_position)

  (*Might want to update this to account for potential overflow exception*)
  (* let scan_number_literal (program,init_position) =
    let start_position=init_position in
    let construct_literal (terminal_pos,is_decimal)=
      let encoding=String.sub program start_position

    let rec scan_literal_helper(pos,is_decimal) *)
  (* let construct_literal *)
  (* let construct_enc
    let rec scan_number_literal_helper(pm,pos,is_decimal) = *)
  (* if pos >= String.length pm *)

  (* pos >=String.length pm || not (Char.Ascii.is_digit (String.get pm pos)) then
          (
            let encoding=String.sub pm start_position (pos-start_position) in
            if is_decimal then (Some(encoding,Decimal (Float.of_string encoding)),pos)
            else (Some(encoding,Integer (int_of_string encoding)),pos)
          )
      else
        match *)

  let is_identifier_start c =
    Char.Ascii.is_lower c || Char.Ascii.is_upper c || c = '_'

  let is_identifier_character c = Char.Ascii.is_alphanum c || c = '_'

  let scan_identifier (program, init_position) =
    let start_position = init_position in
    let rec scan_identifier_helper (pm, pos) =
      if
        pos >= String.length pm
        || not (is_identifier_character (String.get pm pos))
      then (String.sub pm start_position (pos - start_position), pos)
      else scan_identifier_helper (pm, pos + 1)
    in
    scan_identifier_helper (program, init_position)

  (*Goal is to ensure referential transparency*)
  let rec lox_lexer (lex_state, tokens_acc) =
    lex_state.start <- lex_state.current;
    (*Position of current lexeme that is being read*)
    if lex_state.start >= String.length lex_state.program then
      let tokens_res =
        List.rev (create_token (EOF, "", Nil, lex_state.line) :: tokens_acc)
      in
      if lex_state.well_formed then
        { program_tokens = tokens_res; well_formed = true }
      else { program_tokens = tokens_res; well_formed = false }
    else
      let c = String.get lex_state.program lex_state.current in
      lex_state.current <- lex_state.current + 1;
      match c with
      | '(' ->
          lox_lexer
            ( lex_state,
              create_token (LEFT_PAREN, "(", Nil, lex_state.line) :: tokens_acc
            )
      | ')' ->
          lox_lexer
            ( lex_state,
              create_token (RIGHT_PAREN, ")", Nil, lex_state.line) :: tokens_acc
            )
      | '{' ->
          lox_lexer
            ( lex_state,
              create_token (LEFT_BRACE, "{", Nil, lex_state.line) :: tokens_acc
            )
      | '}' ->
          lox_lexer
            ( lex_state,
              create_token (RIGHT_BRACE, "}", Nil, lex_state.line) :: tokens_acc
            )
      | ',' ->
          lox_lexer
            ( lex_state,
              create_token (COMMA, ",", Nil, lex_state.line) :: tokens_acc )
      | '.' ->
          lox_lexer
            ( lex_state,
              create_token (DOT, ".", Nil, lex_state.line) :: tokens_acc )
      | '-' ->
          lox_lexer
            ( lex_state,
              create_token (MINUS, "-", Nil, lex_state.line) :: tokens_acc )
      | '+' ->
          lox_lexer
            ( lex_state,
              create_token (PLUS, "+", Nil, lex_state.line) :: tokens_acc )
      | ';' ->
          lox_lexer
            ( lex_state,
              create_token (SEMICOLON, ";", Nil, lex_state.line) :: tokens_acc
            )
      | '*' ->
          lox_lexer
            ( lex_state,
              create_token (STAR, "*", Nil, lex_state.line) :: tokens_acc )
      | '!' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.current, '=') then (
              lex_state.current <- lex_state.current + 1;
              create_token (BANG_EQUAL, "!=", Nil, lex_state.line))
            else create_token (BANG, "!", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '=' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.current, '=') then (
              lex_state.current <- lex_state.current + 1;
              create_token (EQUAL_EQUAL, "==", Nil, lex_state.line))
            else create_token (EQUAL, "=", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '<' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.current, '=') then (
              lex_state.current <- lex_state.current + 1;
              create_token (LESS_EQUAL, "<=", Nil, lex_state.line))
            else create_token (LESS, "<", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '>' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.current, '=') then (
              lex_state.current <- lex_state.current + 1;
              create_token (GREATER_EQUAL, ">=", Nil, lex_state.line))
            else create_token (GREATER, ">", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '/' ->
          if can_match (lex_state.program, lex_state.current, '/') then (
            lex_state.current <-
              find_end_of_comment (lex_state.program, lex_state.current);
            lox_lexer (lex_state, tokens_acc))
          else
            lox_lexer
              ( lex_state,
                create_token (SLASH, "/", Nil, lex_state.line) :: tokens_acc )
      | ' ' -> lox_lexer (lex_state, tokens_acc)
      | '\r' -> lox_lexer (lex_state, tokens_acc)
      | '\t' -> lox_lexer (lex_state, tokens_acc)
      | '\n' ->
          lex_state.line <- lex_state.line + 1;
          lox_lexer (lex_state, tokens_acc)
      | '"' -> (
          let string_literal_opt, next_line, next_position =
            scan_string_literal
              (lex_state.program, lex_state.line, lex_state.current)
          in
          lex_state.line <- next_line;
          lex_state.current <- next_position;
          match string_literal_opt with
          | Some string_data ->
              lox_lexer
                ( lex_state,
                  create_token
                    ( STRING,
                      "\"" ^ string_data ^ "\"",
                      String string_data,
                      next_line )
                  :: tokens_acc )
          | None ->
              lex_state.well_formed <- false;
              error (Int.to_string next_line, "Unterminated string.");
              lox_lexer (lex_state, tokens_acc))
      | _ ->
          if Char.Ascii.is_digit c then
            (* let number_literal_opt,next_position=scan_number_literal(lex_state.program,lex_state.current) in *)
            raise (Failure "TODO")
          else if is_identifier_start c then (
            let word, next_position =
              scan_identifier (lex_state.program, lex_state.current)
            in
            lex_state.current <- next_position;
            let lox_token =
              match StringMap.find_opt word reserved_keywords with
              | Some keyword_type ->
                  create_token (keyword_type, word, Nil, lex_state.line)
              | None -> create_token (IDENTIFIER, word, Nil, lex_state.line)
            in
            lox_lexer (lex_state, lox_token :: tokens_acc))
          else (
            lex_state.well_formed <- false;
            error
              ( Int.to_string lex_state.line,
                "Unexpected character: " ^ String.of_char c );
            lox_lexer (lex_state, tokens_acc))

  let tokenize file_contents =
    let lex_state =
      {
        start = 0;
        current = 0;
        line = 1;
        program = file_contents;
        well_formed = true;
      }
    in
    lox_lexer (lex_state, [])

  let rec print_lexed_tokens token_list =
    match token_list with
    | [] -> ()
    | t :: ts ->
        print_string (token_to_string t);
        print_newline ();
        print_lexed_tokens ts
end

(*Might want to later make the repl also a module*)
let rec run_repl () =
  Printf.printf ">";
  let line = read_line () in
  if String.is_empty line then exit 0
  else (
    print_string line;
    print_newline ();
    run_repl ())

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

  let lexed_file = Tokenizer.tokenize file_contents in
  Tokenizer.print_lexed_tokens lexed_file.program_tokens;
  if lexed_file.well_formed then () else exit 65
