module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

type number = Integer of int | Decimal of float
type literal = String of string | Number of number | Nil

let number_to_string num =
  match num with
  | Integer i -> string_of_int i ^ ".0"
  | Decimal d ->
      let float_str = string_of_float d in
      if String.get float_str (String.length float_str - 1) = '.' then
        float_str ^ "0"
      else float_str

let report (line, where, message) =
  prerr_endline ("[line " ^ line ^ "] Error" ^ where ^ ": " ^ message)

module Tokenizer = struct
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

  let literal_to_string lox_literal =
    match lox_literal with
    | String s -> s
    | Number n -> number_to_string n
    | Nil -> "null"

  let token_to_string lox_token =
    token_type_to_string lox_token.variant
    ^ " " ^ lox_token.lexeme ^ " "
    ^ literal_to_string lox_token.literal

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

  type state = {
    mutable position : int;
    mutable line : int;
    program : string;
    mutable well_formed : bool;
  }

  let error (line, message) = report (line, "", message)

  (*can advance and match*)
  let can_match (program, idx, m) =
    if idx < String.length program then String.get program idx = m else false

  let rec find_end_of_comment (program, index) =
    if index >= String.length program || String.get program index = '\n' then
      index
    else find_end_of_comment (program, index + 1)

  let scan_string_literal (program, line, init_position) =
    let rec scan_string_literal_helper (l, pos) =
      if pos >= String.length program then (None, l, pos)
      else
        match String.get program pos with
        | '"' ->
            ( Some (String.sub program init_position (pos - init_position)),
              l,
              pos + 1 )
        | '\n' -> scan_string_literal_helper (l + 1, pos + 1)
        | _ -> scan_string_literal_helper (l, pos + 1)
    in
    scan_string_literal_helper (line, init_position)

  (*Might want to update this to account for potential overflow exception*)
  let scan_number_literal (program, position_after_first_digit) =
    let construct_literal (terminal_pos, is_decimal) =
      let encoding =
        String.sub program
          (position_after_first_digit - 1)
          (terminal_pos + 1 - position_after_first_digit)
      in
      if is_decimal then
        (Some (encoding, Decimal (Float.of_string encoding)), terminal_pos)
      else (Some (encoding, Integer (int_of_string encoding)), terminal_pos)
    in
    let rec scan_number_literal_helper (pos, is_decimal) =
      if pos >= String.length program then construct_literal (pos, is_decimal)
      else
        match (String.get program pos, is_decimal) with
        | '.', true -> (None, pos)
        | '.', false -> scan_number_literal_helper (pos + 1, true)
        | c, _ ->
            if Char.Ascii.is_digit c then
              scan_number_literal_helper (pos + 1, is_decimal)
            else construct_literal (pos, is_decimal)
    in
    scan_number_literal_helper (position_after_first_digit, false)

  let is_identifier_start c =
    Char.Ascii.is_lower c || Char.Ascii.is_upper c || c = '_'

  let is_identifier_character c = Char.Ascii.is_alphanum c || c = '_'

  let scan_identifier (program, position_after_first_character) =
    let rec scan_identifier_helper pos =
      if
        pos >= String.length program
        || not (is_identifier_character (String.get program pos))
      then
        ( String.sub program
            (position_after_first_character - 1)
            (pos + 1 - position_after_first_character),
          pos )
      else scan_identifier_helper (pos + 1)
    in
    scan_identifier_helper position_after_first_character

  (*Goal is to ensure referential transparency*)
  let rec lox_lexer (lex_state, tokens_acc) =
    (*Position of current lexeme that is being read*)
    if lex_state.position >= String.length lex_state.program then
      let tokens_res =
        List.rev (create_token (EOF, "", Nil, lex_state.line) :: tokens_acc)
      in
      if lex_state.well_formed then
        { program_tokens = tokens_res; well_formed = true }
      else { program_tokens = tokens_res; well_formed = false }
    else
      let c = String.get lex_state.program lex_state.position in
      lex_state.position <- lex_state.position + 1;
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
            if can_match (lex_state.program, lex_state.position, '=') then (
              lex_state.position <- lex_state.position + 1;
              create_token (BANG_EQUAL, "!=", Nil, lex_state.line))
            else create_token (BANG, "!", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '=' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.position, '=') then (
              lex_state.position <- lex_state.position + 1;
              create_token (EQUAL_EQUAL, "==", Nil, lex_state.line))
            else create_token (EQUAL, "=", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '<' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.position, '=') then (
              lex_state.position <- lex_state.position + 1;
              create_token (LESS_EQUAL, "<=", Nil, lex_state.line))
            else create_token (LESS, "<", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '>' ->
          let lox_token =
            if can_match (lex_state.program, lex_state.position, '=') then (
              lex_state.position <- lex_state.position + 1;
              create_token (GREATER_EQUAL, ">=", Nil, lex_state.line))
            else create_token (GREATER, ">", Nil, lex_state.line)
          in
          lox_lexer (lex_state, lox_token :: tokens_acc)
      | '/' ->
          if can_match (lex_state.program, lex_state.position, '/') then (
            lex_state.position <-
              find_end_of_comment (lex_state.program, lex_state.position);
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
              (lex_state.program, lex_state.line, lex_state.position)
          in
          lex_state.line <- next_line;
          lex_state.position <- next_position;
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
          if Char.Ascii.is_digit c then (
            let number_literal_opt, next_position =
              scan_number_literal (lex_state.program, lex_state.position)
            in
            lex_state.position <- next_position;
            match number_literal_opt with
            | Some (number_str, number_literal) ->
                lox_lexer
                  ( lex_state,
                    create_token
                      (NUMBER, number_str, Number number_literal, lex_state.line)
                    :: tokens_acc )
            | None ->
                lex_state.well_formed <- false;
                error
                  ( Int.to_string lex_state.line,
                    "Number has multiple decimal points" );
                lox_lexer (lex_state, tokens_acc))
          else if is_identifier_start c then (
            let word, next_position =
              scan_identifier (lex_state.program, lex_state.position)
            in
            lex_state.position <- next_position;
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
      { position = 0; line = 1; program = file_contents; well_formed = true }
    in
    lox_lexer (lex_state, [])

  let rec print_lexed_tokens token_list =
    match token_list with
    | [] -> ()
    | t :: ts ->
        print_string (token_to_string t);
        print_newline ();
        print_lexed_tokens ts

  let command file_contents =
    let lexed_file = tokenize file_contents in
    print_lexed_tokens lexed_file.program_tokens;
    if not lexed_file.well_formed then exit 65
end

module Parser = struct
  type state = {
    program_tokens : Tokenizer.token array;
    mutable position : int;
    mutable well_formed : bool;
  }

  exception Unclosed_Parentheses
  exception Unexpected_Word

  (*Precedence is baked into the grammar*)
  type lox_expression = equality

  and equality =
    | Equal of equality * comparison
    | Not_Equal of equality * comparison
    | Comparsion of comparison

  and comparison =
    | Greater of comparison * term
    | Greater_Equal of comparison * term
    | Less of comparison * term
    | Less_Equal of comparison * term
    | Term of term

  and term = Plus of term * factor | Minus of term * factor | Factor of factor

  and factor =
    | Divide of factor * unary
    | Multiply of factor * unary
    | Unary of unary

  and unary = Bang of unary | Negative of unary | Primary of primary

  and primary =
    | Number of number
    | String of string
    | True
    | False
    | Nil
    | Grouping of lox_expression

  type ast = Tree of lox_expression | Empty | Malformed

  let error (token, message) =
    match token.Tokenizer.variant with
    | Tokenizer.EOF -> report (Int.to_string token.line, " at the end", message)
    | _ ->
        report (Int.to_string token.line, " at '" ^ token.lexeme ^ "'", message)

  let get_equality_operator (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.EQUAL_EQUAL -> Some Tokenizer.EQUAL_EQUAL
    | Tokenizer.BANG_EQUAL -> Some Tokenizer.BANG_EQUAL
    | _ -> None

  let get_comparison_operator (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.GREATER -> Some Tokenizer.GREATER
    | Tokenizer.GREATER_EQUAL -> Some Tokenizer.GREATER_EQUAL
    | Tokenizer.LESS -> Some Tokenizer.LESS
    | Tokenizer.LESS_EQUAL -> Some Tokenizer.LESS_EQUAL
    | _ -> None

  let get_term_operator (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.MINUS -> Some Tokenizer.MINUS
    | Tokenizer.PLUS -> Some Tokenizer.PLUS
    | _ -> None

  let get_factor_operator (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.SLASH -> Some Tokenizer.SLASH
    | Tokenizer.STAR -> Some Tokenizer.STAR
    | _ -> None

  let get_unary_operator (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.BANG -> Some Tokenizer.BANG
    | Tokenizer.MINUS -> Some Tokenizer.MINUS
    | _ -> None

  let get_next_token_position (tokens_array, token_index) =
    let retrieved_token = Array.get tokens_array token_index in
    match retrieved_token.Tokenizer.variant with
    | Tokenizer.EOF -> token_index
    | _ -> token_index + 1

  let rec parse_lox_expression parse_state =
    let rec parse_lox_expression_trev (parse_state, tree_acc) =
      let current_operator_variant =
        get_equality_operator (parse_state.program_tokens, parse_state.position)
      in
      match current_operator_variant with
      | Some equality_operator -> (
          parse_state.position <-
            get_next_token_position
              (parse_state.program_tokens, parse_state.position);
          let right = parse_comparison_expression parse_state in
          match equality_operator with
          | Tokenizer.EQUAL_EQUAL ->
              parse_lox_expression_trev (parse_state, Equal (tree_acc, right))
          | Tokenizer.BANG_EQUAL ->
              parse_lox_expression_trev
                (parse_state, Not_Equal (tree_acc, right))
          | _ -> assert false)
      | None -> tree_acc
    in
    let comp = parse_comparison_expression parse_state in
    parse_lox_expression_trev (parse_state, Comparsion comp)

  and parse_comparison_expression parse_state =
    let rec parse_comparsion_expression_trev (parse_state, tree_acc) =
      let current_operator_variant =
        get_comparison_operator
          (parse_state.program_tokens, parse_state.position)
      in
      match current_operator_variant with
      | Some comparsion_operator -> (
          parse_state.position <-
            get_next_token_position
              (parse_state.program_tokens, parse_state.position);
          let right = parse_term_expression parse_state in
          match comparsion_operator with
          | Tokenizer.GREATER ->
              parse_comparsion_expression_trev
                (parse_state, Greater (tree_acc, right))
          | Tokenizer.GREATER_EQUAL ->
              parse_comparsion_expression_trev
                (parse_state, Greater_Equal (tree_acc, right))
          | Tokenizer.LESS ->
              parse_comparsion_expression_trev
                (parse_state, Less (tree_acc, right))
          | Tokenizer.LESS_EQUAL ->
              parse_comparsion_expression_trev
                (parse_state, Less_Equal (tree_acc, right))
          | _ -> assert false)
      | None -> tree_acc
    in
    let term = parse_term_expression parse_state in
    parse_comparsion_expression_trev (parse_state, Term term)

  and parse_term_expression parse_state =
    let rec parse_term_expression_trev (parse_state, tree_acc) =
      let current_operator_variant =
        get_term_operator (parse_state.program_tokens, parse_state.position)
      in
      match current_operator_variant with
      | Some term_operator -> (
          parse_state.position <-
            get_next_token_position
              (parse_state.program_tokens, parse_state.position);
          let right = parse_factor_expression parse_state in
          match term_operator with
          | Tokenizer.MINUS ->
              parse_term_expression_trev (parse_state, Minus (tree_acc, right))
          | Tokenizer.PLUS ->
              parse_term_expression_trev (parse_state, Plus (tree_acc, right))
          | _ -> assert false)
      | None -> tree_acc
    in
    let factor = parse_factor_expression parse_state in
    parse_term_expression_trev (parse_state, Factor factor)

  and parse_factor_expression parse_state =
    let rec parse_factor_expression_trev (parse_state, tree_acc) =
      let current_operator_variant =
        get_factor_operator (parse_state.program_tokens, parse_state.position)
      in
      match current_operator_variant with
      | Some factor_operator -> (
          parse_state.position <-
            get_next_token_position
              (parse_state.program_tokens, parse_state.position);
          let right = parse_unary_expression parse_state in
          match factor_operator with
          | Tokenizer.SLASH ->
              parse_factor_expression_trev
                (parse_state, Divide (tree_acc, right))
          | Tokenizer.STAR ->
              parse_factor_expression_trev
                (parse_state, Multiply (tree_acc, right))
          | _ -> assert false)
      | None -> tree_acc
    in
    let unary = parse_unary_expression parse_state in
    parse_factor_expression_trev (parse_state, Unary unary)

  and parse_unary_expression parse_state =
    let rec reconstruct_unary_expression (operator_sequence, unary_exp) =
      match operator_sequence with
      | [] -> unary_exp
      | Tokenizer.BANG :: suffix ->
          reconstruct_unary_expression (suffix, Bang unary_exp)
      | Tokenizer.MINUS :: suffix ->
          reconstruct_unary_expression (suffix, Negative unary_exp)
      | _ -> assert false
    in
    let rec parse_unary_expression_trev (parse_state, unary_stack) =
      let current_operator_variant =
        get_unary_operator (parse_state.program_tokens, parse_state.position)
      in
      match current_operator_variant with
      | Some unary_operator -> (
          parse_state.position <-
            get_next_token_position
              (parse_state.program_tokens, parse_state.position);
          match unary_operator with
          | Tokenizer.BANG ->
              parse_unary_expression_trev
                (parse_state, Tokenizer.BANG :: unary_stack)
          | Tokenizer.MINUS ->
              parse_unary_expression_trev
                (parse_state, Tokenizer.MINUS :: unary_stack)
          | _ -> assert false)
      | None ->
          let primary = parse_primary_expression parse_state in
          reconstruct_unary_expression (unary_stack, Primary primary)
    in
    parse_unary_expression_trev (parse_state, [])

  and parse_primary_expression parse_state =
    (*if not then have an error else*)
    let current_token =
      Array.get parse_state.program_tokens parse_state.position
    in
    (*Advance to subsequent token for continuation*)
    parse_state.position <-
      get_next_token_position (parse_state.program_tokens, parse_state.position);

    match current_token.variant with
    | Tokenizer.FALSE -> False
    | Tokenizer.TRUE -> True
    | Tokenizer.NIL -> Nil
    | Tokenizer.NUMBER -> (
        match current_token.literal with
        | Number n -> Number n
        | _ -> assert false)
    | Tokenizer.STRING -> (
        match current_token.literal with
        | String s -> String s
        | _ -> assert false)
    | Tokenizer.LEFT_PAREN -> (
        let expr = parse_lox_expression parse_state in
        let next_token =
          Array.get parse_state.program_tokens parse_state.position
        in
        match next_token.variant with
        | Tokenizer.RIGHT_PAREN ->
            (*Consume the closing parentheses*)
            parse_state.position <-
              get_next_token_position
                (parse_state.program_tokens, parse_state.position);
            Grouping expr
        | _ ->
            parse_state.well_formed <- false;
            error (current_token, "Expect expression");
            raise Unclosed_Parentheses)
    | _ ->
        parse_state.well_formed <- false;
        error (current_token, " Unexpected character:" ^ current_token.lexeme);
        raise Unexpected_Word

  (*Serialization constructed in preorder*)
  let rec serialize_lox_expression exp =
    match exp with
    | Equal (left, right) ->
        "(== "
        ^ serialize_lox_expression left
        ^ " "
        ^ serialize_comparsion_expression right
        ^ ")"
    | Not_Equal (left, right) ->
        "(!= "
        ^ serialize_lox_expression left
        ^ " "
        ^ serialize_comparsion_expression right
        ^ ")"
    | Comparsion comp -> serialize_comparsion_expression comp

  and serialize_comparsion_expression exp =
    match exp with
    | Greater (left, right) ->
        "(> "
        ^ serialize_comparsion_expression left
        ^ " "
        ^ serialize_term_expression right
        ^ ")"
    | Greater_Equal (left, right) ->
        "(>= "
        ^ serialize_comparsion_expression left
        ^ " "
        ^ serialize_term_expression right
        ^ ")"
    | Less (left, right) ->
        "(< "
        ^ serialize_comparsion_expression left
        ^ " "
        ^ serialize_term_expression right
        ^ ")"
    | Less_Equal (left, right) ->
        "(<= "
        ^ serialize_comparsion_expression left
        ^ " "
        ^ serialize_term_expression right
        ^ ")"
    | Term term -> serialize_term_expression term

  and serialize_term_expression exp =
    match exp with
    | Plus (left, right) ->
        "(+ "
        ^ serialize_term_expression left
        ^ " "
        ^ serialize_factor_expression right
        ^ ")"
    | Minus (left, right) ->
        "(- "
        ^ serialize_term_expression left
        ^ " "
        ^ serialize_factor_expression right
        ^ ")"
    | Factor factor -> serialize_factor_expression factor

  and serialize_factor_expression exp =
    match exp with
    | Divide (left, right) ->
        "(/ "
        ^ serialize_factor_expression left
        ^ " "
        ^ serialize_unary_expression right
        ^ ")"
    | Multiply (left, right) ->
        "(* "
        ^ serialize_factor_expression left
        ^ " "
        ^ serialize_unary_expression right
        ^ ")"
    | Unary unary -> serialize_unary_expression unary

  and serialize_unary_expression exp =
    match exp with
    | Bang exp' -> "(! " ^ serialize_unary_expression exp' ^ ")"
    | Negative exp' -> "(- " ^ serialize_unary_expression exp' ^ ")"
    | Primary primary -> serialize_primary_expression primary

  and serialize_primary_expression exp =
    match exp with
    | Number n -> number_to_string n
    | String s -> s
    | False -> "false"
    | True -> "true"
    | Nil -> "nil"
    | Grouping exp' -> "(group " ^ serialize_lox_expression exp' ^ ")"

  let parse program_token_list =
    match program_token_list with
    | [] -> Malformed
    | first_token :: suffix -> (
        match first_token.Tokenizer.variant with
        | Tokenizer.EOF -> Empty
        | _ -> (
            let parser_state =
              {
                program_tokens = Array.of_list program_token_list;
                position = 0;
                well_formed = true;
              }
            in
            match parse_lox_expression parser_state with
            | program_exp -> Tree program_exp
            | exception Unclosed_Parentheses -> Malformed
            | exception Unexpected_Word -> Malformed))

  let command file_contents =
    let lexed_file = Tokenizer.tokenize file_contents in
    if not lexed_file.well_formed then exit 65
    else
      let file_ast = parse lexed_file.program_tokens in
      match file_ast with
      | Tree exp -> print_string (serialize_lox_expression exp)
      | Empty -> ()
      | Malformed -> exit 65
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

  let recognized_commands = StringSet.of_list [ "tokenize"; "parse" ] in
  let command = Sys.argv.(1) in
  let filename = Sys.argv.(2) in

  if not (StringSet.mem command recognized_commands) then (
    Printf.eprintf "Unknown command: %s\n" command;
    exit 1);

  let file_contents = In_channel.with_open_text filename In_channel.input_all in

  match command with
  | "tokenize" -> Tokenizer.command file_contents
  | "parse" -> Parser.command file_contents
  | _ -> assert false
