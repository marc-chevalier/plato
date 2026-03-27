open OUnit2

open Plato.Shlex

let data = {|x|x|
foo bar|foo|bar|
 foo bar|foo|bar|
 foo bar |foo|bar|
foo   bar    bla     fasel|foo|bar|bla|fasel|
x y  z              xxxx|x|y|z|xxxx|
\x bar|\|x|bar|
\ x bar|\|x|bar|
\ bar|\|bar|
foo \x bar|foo|\|x|bar|
foo \ x bar|foo|\|x|bar|
foo \ bar|foo|\|bar|
foo "bar" bla|foo|"bar"|bla|
"foo" "bar" "bla"|"foo"|"bar"|"bla"|
"foo" bar "bla"|"foo"|bar|"bla"|
"foo" bar bla|"foo"|bar|bla|
foo 'bar' bla|foo|'bar'|bla|
'foo' 'bar' 'bla'|'foo'|'bar'|'bla'|
'foo' bar 'bla'|'foo'|bar|'bla'|
'foo' bar bla|'foo'|bar|bla|
blurb foo"bar"bar"fasel" baz|blurb|foo"bar"bar"fasel"|baz|
blurb foo'bar'bar'fasel' baz|blurb|foo'bar'bar'fasel'|baz|
""|""|
''|''|
foo "" bar|foo|""|bar|
foo '' bar|foo|''|bar|
foo "" "" "" bar|foo|""|""|""|bar|
foo '' '' '' bar|foo|''|''|''|bar|
\""|\|""|
"\"|"\"|
"foo\ bar"|"foo\ bar"|
"foo\\ bar"|"foo\\ bar"|
"foo\\ bar\"|"foo\\ bar\"|
"foo\\" bar\""|"foo\\"|bar|\|""|
"foo\\ bar\" dfadf"|"foo\\ bar\"|dfadf"|
"foo\\\ bar\" dfadf"|"foo\\\ bar\"|dfadf"|
"foo\\\x bar\" dfadf"|"foo\\\x bar\"|dfadf"|
"foo\x bar\" dfadf"|"foo\x bar\"|dfadf"|
\''|\|''|
'foo\ bar'|'foo\ bar'|
'foo\\ bar'|'foo\\ bar'|
"foo\\\x bar\" df'a\ 'df'|"foo\\\x bar\"|df'a|\|'df'|
\"foo"|\|"foo"|
\"foo"\x|\|"foo"|\|x|
"foo\x"|"foo\x"|
"foo\ "|"foo\ "|
foo\ xx|foo|\|xx|
foo\ x\x|foo|\|x|\|x|
foo\ x\x\""|foo|\|x|\|x|\|""|
"foo\ x\x"|"foo\ x\x"|
"foo\ x\x\\"|"foo\ x\x\\"|
"foo\ x\x\\""foobar"|"foo\ x\x\\"|"foobar"|
"foo\ x\x\\"\''"foobar"|"foo\ x\x\\"|\|''|"foobar"|
"foo\ x\x\\"\'"fo'obar"|"foo\ x\x\\"|\|'"fo'|obar"|
"foo\ x\x\\"\'"fo'obar" 'don'\''t'|"foo\ x\x\\"|\|'"fo'|obar"|'don'|\|''|t'|
'foo\ bar'|'foo\ bar'|
'foo\\ bar'|'foo\\ bar'|
foo\ bar|foo|\|bar|
foo#bar\nbaz|foobaz|
:-) ;-)|:|-|)|;|-|)|
áéíóú|á|é|í|ó|ú|
|}

let posix_data = {|x|x|
foo bar|foo|bar|
 foo bar|foo|bar|
 foo bar |foo|bar|
foo   bar    bla     fasel|foo|bar|bla|fasel|
x y  z              xxxx|x|y|z|xxxx|
\x bar|x|bar|
\ x bar| x|bar|
\ bar| bar|
foo \x bar|foo|x|bar|
foo \ x bar|foo| x|bar|
foo \ bar|foo| bar|
foo "bar" bla|foo|bar|bla|
"foo" "bar" "bla"|foo|bar|bla|
"foo" bar "bla"|foo|bar|bla|
"foo" bar bla|foo|bar|bla|
foo 'bar' bla|foo|bar|bla|
'foo' 'bar' 'bla'|foo|bar|bla|
'foo' bar 'bla'|foo|bar|bla|
'foo' bar bla|foo|bar|bla|
blurb foo"bar"bar"fasel" baz|blurb|foobarbarfasel|baz|
blurb foo'bar'bar'fasel' baz|blurb|foobarbarfasel|baz|
""||
''||
foo "" bar|foo||bar|
foo '' bar|foo||bar|
foo "" "" "" bar|foo||||bar|
foo '' '' '' bar|foo||||bar|
\"|"|
"\""|"|
"foo\ bar"|foo\ bar|
"foo\\ bar"|foo\ bar|
"foo\\ bar\""|foo\ bar"|
"foo\\" bar\"|foo\|bar"|
"foo\\ bar\" dfadf"|foo\ bar" dfadf|
"foo\\\ bar\" dfadf"|foo\\ bar" dfadf|
"foo\\\x bar\" dfadf"|foo\\x bar" dfadf|
"foo\x bar\" dfadf"|foo\x bar" dfadf|
\'|'|
'foo\ bar'|foo\ bar|
'foo\\ bar'|foo\\ bar|
"foo\\\x bar\" df'a\ 'df"|foo\\x bar" df'a\ 'df|
\"foo|"foo|
\"foo\x|"foox|
"foo\x"|foo\x|
"foo\ "|foo\ |
foo\ xx|foo xx|
foo\ x\x|foo xx|
foo\ x\x\"|foo xx"|
"foo\ x\x"|foo\ x\x|
"foo\ x\x\\"|foo\ x\x\|
"foo\ x\x\\""foobar"|foo\ x\x\foobar|
"foo\ x\x\\"\'"foobar"|foo\ x\x\'foobar|
"foo\ x\x\\"\'"fo'obar"|foo\ x\x\'fo'obar|
"foo\ x\x\\"\'"fo'obar" 'don'\''t'|foo\ x\x\'fo'obar|don't|
"foo\ x\x\\"\'"fo'obar" 'don'\''t' \\|foo\ x\x\'fo'obar|don't|\|
'foo\ bar'|foo\ bar|
'foo\\ bar'|foo\\ bar|
foo\ bar|foo bar|
foo#bar\nbaz|foo|baz|
:-) ;-)|:-)|;-)|
áéíóú|áéíóú|
|}

let data =
  String.split_on_char '\n' data
  |> List.map (fun x -> Plato.List.slice ~stop:~-1 (String.split_on_char '|' x))
  |> List.map (function
      | [] -> []
      | t::q -> Re.replace_string (Re.compile (Re.str "\\n")) ~by:"\n" t::q
    )

let posix_data =
  String.split_on_char '\n' posix_data
  |> List.map (fun x -> Plato.List.slice ~stop:~-1 (String.split_on_char '|' x))
  |> List.map (function
      | [] -> []
      | t::q -> Re.replace_string (Re.compile (Re.str "\\n")) ~by:"\n" t::q
    )

let split_test (data: string list list) (comments: bool) _ : unit =
  List.iteri
    (fun i data ->
       match data with
       | [] -> ()
       | t::q ->
         let actual =
           if true then
             Plato.Shlex.split ~comments t
           else
             let lex = Shlex.make ~posix:true t in
             let lex = {lex with whitespace_split = true; debug = if i = 29 then 3 else 0} in
             Shlex.to_list lex
         in
         assert_equal
           ~msg:(string_of_int i)
           ~cmp:(List.equal String.equal)
           ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
           q
           actual
    )
    data

let test_split_posix : test =
  "split_posix" >:: split_test posix_data true

let test_syntax_split_ampersand_and_pipe : test =
  let test _ : unit =
    List.iter
      (fun delimiter ->
         let src = [
           Format.asprintf "echo hi %s echo bye" delimiter;
           Format.asprintf "echo hi%secho bye" delimiter;
         ]
         in
         let reference = ["echo"; "hi"; delimiter; "echo"; "bye"] in
         List.iter
           (fun ss ->
              List.iter
                (fun ws ->
                   let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
                   let s = {s with whitespace_split = ws} in
                   let result = Shlex.to_list s in
                   assert_equal
                     ~msg:(Format.asprintf "ss=%s; ws=%b" ss ws)
                     ~cmp:(List.equal String.equal)
                     ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
                     reference
                     result
                )
                [false; true]
           )
           src
      )
      ["&&"; "&"; "|&"; ";&"; ";;&"; "||"; "|"; "&|"; ";|"; ";;|"]
  in
  "syntax_split_ampersand_and_pipe" >:: test

let test_syntax_split_semicolon : test =
  let test _ : unit =
    List.iter
      (fun delimiter ->
         let src = [
           Format.asprintf "echo hi %s echo bye" delimiter;
           Format.asprintf "echo hi%s echo bye" delimiter;
           Format.asprintf "echo hi%secho bye" delimiter;
         ]
         in
         let reference = ["echo"; "hi"; delimiter; "echo"; "bye"] in
         List.iter
           (fun ss ->
              List.iter
                (fun ws ->
                   let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
                   let s = {s with whitespace_split = ws} in
                   let result = Shlex.to_list s in
                   assert_equal
                     ~msg:(Format.asprintf "ss=%s; ws=%b" ss ws)
                     ~cmp:(List.equal String.equal)
                     ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
                     reference
                     result
                )
                [false; true]
           )
           src
      )
      [";"; ";;"; ";&"; ";;&"]
  in
  "syntax_split_semicolon" >:: test

let test_syntax_split_redirect : test =
  let test _ : unit =
    List.iter
      (fun delimiter ->
         let src = [
           Format.asprintf "echo hi %s echo" delimiter;
           Format.asprintf "echo hi%s echo" delimiter;
           Format.asprintf "echo hi%secho" delimiter;
         ]
         in
         let reference = ["echo"; "hi"; delimiter; "echo"] in
         List.iter
           (fun ss ->
              List.iter
                (fun ws ->
                   let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
                   let s = {s with whitespace_split = ws} in
                   let result = Shlex.to_list s in
                   assert_equal
                     ~msg:(Format.asprintf "ss=%s; ws=%b" ss ws)
                     ~cmp:(List.equal String.equal)
                     ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
                     reference
                     result
                )
                [false; true]
           )
           src
      )
      ["<"; "|"]
  in
  "syntax_split_redirect" >:: test

let test_syntax_split_paren : test =
  let test _ : unit =
    let src = [
      Format.asprintf "( echo hi )";
      Format.asprintf "(echo hi)";
    ]
    in
    let reference = ["("; "echo"; "hi"; ")"] in
    List.iter
      (fun ss ->
         List.iter
           (fun ws ->
              let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
              let s = {s with whitespace_split = ws} in
              let result = Shlex.to_list s in
              assert_equal
                ~msg:(Format.asprintf "ss=%s; ws=%b" ss ws)
                ~cmp:(List.equal String.equal)
                ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
                reference
                result
           )
           [false; true]
      )
      src
  in
  "syntax_split_paren" >:: test

let test_syntax_split_custom : test =
  let test _ : unit =
    let ss = "~/a&&b-c --color=auto||d *.py?" in
    let reference = ["~/a"; "&"; "&"; "b-c"; "--color=auto"; "||"; "d"; "*.py?"] in
    let s = Shlex.make ~punctuation_chars:"|" ss in
    let result = Shlex.to_list s in
    let () =
      assert_equal
        ~msg:(Format.asprintf "ss=%s; ws=false" ss)
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        reference
        result
    in
    let reference = ["~/a&&b-c"; "--color=auto"; "||"; "d"; "*.py?"] in
    let s = Shlex.make ~punctuation_chars:"|" ss in
    let s = {s with whitespace_split=true} in
    let result = Shlex.to_list s in
    let () =
      assert_equal
        ~msg:(Format.asprintf "ss=%s; ws=true" ss)
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        reference
        result
    in
    ()
  in
  "syntax_split_custom" >:: test

let test_token_types : test =
  let test _ : unit =
    List.iter
      (fun (source, expected) ->
         let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation source in
         let observed = ref [] in
         let break = ref false in
         while not !break do
           let t = Shlex.get_token s in
           if t == s.eof then
             break := true
           else
             let tt =
               match t with
               | None -> "a"
               | Some t ->
                 if Stdlib.String.exists Stdlib.(Char.equal t.[0]) s.punctuation_chars then
                   "c"
                 else
                   "a"
             in
             observed := (t, tt) :: !observed
         done;
         assert_equal
           ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list (Ocolor_format.pp_pair (Ocolor_format.pp_option Format.pp_print_string) Format.pp_print_string)) l)
           expected
           (List.rev !observed)
      )
      [
        "a && b || c", [(Some "a", "a"); (Some "&&", "c"); (Some "b", "a"); (Some "||", "c"); (Some "c", "a")];
      ]
  in
  "token_types" >:: test

let test_punctuation_in_word_chars : test =
  let test _ : unit =
    let s = Shlex.make ~punctuation_chars:"_" "a_b__c" in
    let () = assert_bool "_ not in s.wordchars" (not (String.exists (Char.equal '_') s.wordchars)) in
    assert_equal
      ~cmp:(List.equal String.equal)
      ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
      ["a"; "_"; "b"; "__"; "c"]
      (Shlex.to_list s)
  in
  "punctuation_in_word_chars" >:: test

let test_punctuation_with_whitespace_split : test =
  let test _ : unit =
    let s = Shlex.make ~punctuation_chars:"&" "a  && b  ||  c" in
    let () =
      assert_equal
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        ["a"; "&&"; "b"; "|"; "|"; "c"]
        (Shlex.to_list s)
    in
    let s = Shlex.make ~punctuation_chars:"&" "a  && b  ||  c" in
    let s = {s with whitespace_split = true} in
    let () =
      assert_equal
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        ["a"; "&&"; "b"; "||"; "c"]
        (Shlex.to_list s)
    in
    ()
  in
  "punctuation_with_whitespace_split" >:: test

let test_punctuation_with_posix : test =
  let test _ : unit =
    let s = Shlex.make ~posix:true ~punctuation_chars:Shlex.default_punctuation "f >\"abc\"" in
    let () =
      assert_equal
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        ["f"; ">"; "abc"]
        (Shlex.to_list s)
    in
    let s = Shlex.make ~posix:true ~punctuation_chars:Shlex.default_punctuation "f >\\\"abc\\\"" in
    let () =
      assert_equal
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        ["f"; ">"; "\"abc\""]
        (Shlex.to_list s)
    in
    ()
  in
  "punctuation_with_posix" >:: test

let test_empty_string_handling : test =
  let test _ : unit =
    let expected = [""; ")"; "abc"] in
    let () =
      List.iter
        (fun punct ->
           let s = Shlex.make ~punctuation_chars:punct ~posix:true "'')abc" in
           let slist = Shlex.to_list s in
           assert_equal
             ~cmp:(List.equal String.equal)
             ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
             expected
             slist
        )
        [""; Shlex.default_punctuation]
    in
    let expected = ["''"; ")"; "abc"] in
    let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation "'')abc" in
    assert_equal
      ~cmp:(List.equal String.equal)
      ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
      expected
      (Shlex.to_list s)
  in
  "empty_string_handling" >:: test


let test_unicode_handling : test =
  let test _ : unit =
    let ss = "\u{2119}\u{01b4}\u{2602}\u{210c}\u{00f8}\u{1f24}" in
    let expected = ["\u{2119}\u{01b4}\u{2602}\u{210c}\u{00f8}\u{1f24}"] in
    let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
    let s = {s with whitespace_split = true} in
    let () =
      assert_equal
        ~cmp:(List.equal String.equal)
        ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
        expected
        (Shlex.to_list s)
    in
    let expected = ["\u{2119}"; "\u{01b4}"; "\u{2602}"; "\u{210c}"; "\u{00f8}"; "\u{1f24}"] in
    let s = Shlex.make ~punctuation_chars:Shlex.default_punctuation ss in
    assert_equal
      ~cmp:(List.equal String.equal)
      ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
      expected
      (Shlex.to_list s)
  in
  "unicode_handling" >:: test

let test_quote : test =
  let test _ : unit =
    let safeunquoted = Plato.String.ascii_letters ^ Plato.String.digits ^ "@%_-+=:,./" in
    let unicode_sample = "\xe9\xe0\xdf" in
    let unsafe = "\"`$\\!" ^ unicode_sample in
    let () =
      assert_equal
        ~cmp:(String.equal)
        ~printer:(fun s -> s)
        "''"
        (quote "")
    in
    let () =
      assert_equal
        ~cmp:(String.equal)
        ~printer:(fun s -> s)
        safeunquoted
        (quote safeunquoted)
    in
    let () =
      assert_equal
        ~cmp:(String.equal)
        ~printer:(fun s -> s)
        "'test file name'"
        (quote "test file name")
    in
    let () =
      String.iter
        (fun u ->
           assert_equal
             ~cmp:(String.equal)
             ~printer:(fun s -> s)
             (Format.asprintf "'test%cname'" u)
             (quote (Format.asprintf "test%cname" u))
        )
        unsafe
    in
    let () =
      String.iter
        (fun u ->
           assert_equal
             ~cmp:(String.equal)
             ~printer:(fun s -> s)
             (Format.asprintf "'test%c'\"'\"'name'\"'\"''" u)
             (quote (Format.asprintf "test%c'name'" u))
        )
        unsafe
    in
    ()
  in
  "quote" >:: test

let test_join : test =
  let test _ : unit =
    List.iter
      (fun (split_command, command) ->
         let joined = join split_command in
         assert_equal
           ~cmp:(String.equal)
           ~printer:(fun s -> s)
           command
           joined
      )
      [
        (["a "; "b"], "'a ' b");
        (["a"; " b"], "a ' b'");
        (["a"; " "; "b"], "a ' ' b");
        (["\"a"; "b\""], "'\"a' 'b\"'");
      ]
  in
  "join" >:: test

let test_join_roundtrip : test =
  let test _ : unit =
    List.iter
      (fun command ->
         match command with
         | [] -> ()
         | command::split_command ->
           let joined = join split_command in
           let resplit = split joined in
           assert_equal
             ~msg:command
             ~cmp:(List.equal String.equal)
             ~printer:(fun l -> Format.asprintf "%a" (Ocolor_format.pp_list Format.pp_print_string) l)
             split_command
             resplit
      )
      (data@posix_data)
  in
  "join_round_trip" >:: test

let test : test =
  "shlex" >::: [
    test_split_posix;
    test_syntax_split_ampersand_and_pipe;
    test_syntax_split_semicolon;
    test_syntax_split_redirect;
    test_syntax_split_paren;
    test_syntax_split_custom;
    test_token_types;
    test_punctuation_in_word_chars;
    test_punctuation_with_whitespace_split;
    test_punctuation_with_posix;
    test_empty_string_handling;
    (* test_unicode_handling; *)
    test_quote;
    test_join;
    test_join_roundtrip;
  ]
