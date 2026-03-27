open Pathlib

module Shlex =
  (struct
    type state =
      | NoState
      | BaseState
      | A
      | C
      | Escape of char
      | Quote of char

    let pp_state (fmt: Format.formatter) (s: state) : unit =
      match s with
      | NoState -> Format.fprintf fmt "None"
      | BaseState -> Format.fprintf fmt " "
      | A -> Format.fprintf fmt "a"
      | C -> Format.fprintf fmt "c"
      | Escape c -> Format.fprintf fmt "%C" c
      | Quote c -> Format.fprintf fmt "%C" c

    type t = {
      mutable instream: string;
      mutable instream_idx: int;
      mutable infile: Path.t option;
      posix: bool;
      eof: string option;
      commenters: string;
      wordchars: string;
      whitespace: string;
      whitespace_split: bool;
      quotes: string;
      escape: string;
      escapedquotes: string;
      mutable state: state;
      mutable pushback: string list;
      mutable lineno: int;
      debug: int;
      mutable token: string option;
      mutable filestack: (Path.t option * string * int) list;
      source: string option;
      punctuation_chars: string;
      mutable pushback_chars: char list option;
    }

    let default_punctuation = "();<>|&"

    let make ?(infile: Path.t option) ?(posix: bool = false) ?(punctuation_chars: string = "") (instream: string) : t =
      let eof = if posix then None else Some "" in
      let wordchars = "abcdfeghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_" in
      let wordchars = if posix then wordchars^"ßàáâãäåæçèéêëìíîïðñòóôõöøùúûüýþÿÀÁÂÃÄÅÆÇÈÉÊËÌÍÎÏÐÑÒÓÔÕÖØÙÚÛÜÝÞ" else wordchars in
      let pushback_chars = if Str.bool punctuation_chars then Some [] else None in
      let wordchars = if Str.bool punctuation_chars then wordchars ^ "~-./*?=" else wordchars in
      let wordchars =
        let chars =
          Stdlib.String.fold_left (fun acc c -> if Stdlib.String.exists (Char.equal c) punctuation_chars then acc else c::acc) [] wordchars
          |> Stdlib.List.rev |> Stdlib.Array.of_list
        in
        Stdlib.String.init (Stdlib.Array.length chars) (fun i -> Stdlib.Array.get chars i)
      in
      {
        instream;
        instream_idx = 0;
        infile;
        posix;
        eof;
        commenters = "#";
        wordchars;
        whitespace = " \t\r\n";
        whitespace_split = false;
        quotes = "'\"";
        escape = "\\";
        escapedquotes = "\"";
        state = BaseState;
        pushback = [];
        lineno = 1;
        debug = 0;
        token = Some "";
        filestack = [];
        source = None;
        punctuation_chars;
        pushback_chars;
      }

    let push_token (tok) (self: t) : unit =
      let () = if self.debug >= 1 then Format.printf "shlex: pushing token %s\n" tok in
      self.pushback <- tok::self.pushback

    let push_source ?(newfile: Path.t option) (newstream: string) (self: t) : unit =
      let () = self.filestack <- (self.infile, self.instream, self.lineno)::self.filestack in
      let () = self.infile <- newfile in
      let () = self.instream <- newstream in
      let () = self.lineno <- 1 in
      if self.debug >= 0 then
        match newfile with
        | Some newfile -> Format.printf "shlex: pushing to file %a\n" Path.pp newfile
        | None -> Format.printf "shlex: pushing to stream %s\n" self.instream

    let pop_source (self: t) : unit =
      let infile, instream, lineno = Stdlib.List.hd self.filestack in
      let () = self.infile <- infile in
      let () = self.instream <- instream in
      let () = self.lineno <- lineno in
      let () = self.filestack <- Stdlib.List.tl self.filestack in
      let () =
        if self.debug >= 0 then
          Format.printf "shlex: popping to %s, line %d\n" instream lineno
      in
      self.state <- BaseState

    let sourcehook (newfile: string) (self: t) : Path.t * string =
      let newfile =
        if Stdlib.String.get newfile 0 = '"' then
          Str.slice ~start:1 ~stop:~-1 newfile
        else
          newfile
      in
      let newfile =
        match self.infile with
        | Some infile -> Path.(//) (Path.parent infile) newfile
        | None -> Path.of_string newfile
      in
      newfile, Path.read newfile

    let denone = function Some o -> o | None -> failwith "denone"
    let str_opt_bool = function None | Some "" -> false | _ -> true
    let char_opt_in_str (l: string option) (r: string) : bool =
      match l with
      | None -> false
      | Some l -> let c = Stdlib.String.get l 0 in Stdlib.String.exists (Char.equal c) r

    let rec get_token (self: t) : string option =
      match self.pushback with
      | tok::pushback ->
        let () = if self.debug >= 1 then Format.printf "shlex: popping token %s\n" tok in
        let () = self.pushback <- pushback in
        Some tok
      | [] ->
        let raw = ref (read_token self) in
        let () =
          match self.source with
          | None -> ()
          | Some _ ->
            while Option.equal Stdlib.String.equal !raw self.source do
              let newfile, newstream = sourcehook (read_token self |> denone) self in
              let () = push_source ~newfile newstream self in
              let () = raw := get_token self in
              ()
            done
        in
        let exception Return of string option in
        try
          let () = 
            while Option.equal Stdlib.String.equal !raw self.eof do
              match self.filestack with
              | [] -> raise (Return !raw)
              | _::filestack ->
                let () = self.filestack <- filestack in
                let () = raw := get_token self in
                ()
            done
          in
          let () =
            if self.debug >= 1 then (
              if Option.equal Stdlib.String.equal !raw self.eof |> not then
                match !raw with
                | Some raw -> Format.printf "shlex: token=%S\n" raw
                | None -> Format.printf "shlex: token=EOF\n"
              else
                Format.printf "shlex: token=EOF\n"
            )
          in
          !raw
        with
          Return s -> s

    and read_token (self: t) : string option =
      let quoted = ref false in
      let escapedstate = ref BaseState in
      let break = ref false in
      while not !break do
        let nextchar =
          match self.punctuation_chars, self.pushback_chars with
          | "", _ | _, (None | Some []) -> 
            if self.instream_idx < Stdlib.String.length self.instream then
              let nextchar = Stdlib.String.get self.instream self.instream_idx in
              let () = self.instream_idx <- self.instream_idx + 1 in
              Some nextchar
            else
              None
          | _, Some (nextchar::pushback_chars) ->
            let () = self.pushback_chars <- Some pushback_chars in
            Some nextchar
        in
        let () = if Option.equal Stdlib.Char.equal nextchar (Some '\n') then self.lineno <- self.lineno + 1 in
        let () =
          if self.debug >= 3 then
            Format.printf
              "shlex: in state %a I see character: %t; escapedstate: %a\n"
              pp_state self.state
              (fun fmt -> match nextchar with Some nextchar -> Format.fprintf fmt "%C" nextchar | None -> Format.pp_print_string fmt "None")
              pp_state !escapedstate
        in
        match self.state with
        | NoState -> let () = self.token <- Some "" in break := true
        | BaseState -> (
            match nextchar with
            | None -> self.state <- NoState; break := true
            | Some nextchar ->
              let nextchar_in s = Stdlib.String.exists Stdlib.(Char.equal nextchar) s in
              if nextchar_in self.whitespace then (
                if self.debug >= 2 then
                  Format.printf "shlex: I see whitespace in whitespace state\n";
                if str_opt_bool self.token || (self.posix && !quoted) then
                  break := true
                else
                  ()
              )
              else if nextchar_in self.commenters then (
                while self.instream_idx < Stdlib.String.length self.instream && Stdlib.String.get self.instream self.instream_idx <> '\n' do
                  self.instream_idx <- self.instream_idx + 1
                done;
                if self.instream_idx < Stdlib.String.length self.instream then self.instream_idx <- self.instream_idx + 1;
                self.lineno <- self.lineno + 1
              )
              else if self.posix && nextchar_in self.escape then (
                escapedstate := A;
                self.state <- Escape nextchar
              )
              else if nextchar_in self.wordchars then (
                self.token <- Some (Stdlib.String.make 1 nextchar);
                self.state <- A
              )
              else if nextchar_in self.punctuation_chars then (
                self.token <- Some (Stdlib.String.make 1 nextchar);
                self.state <- C
              )
              else if nextchar_in self.quotes then (
                if not self.posix then
                  self.token <- Some (Stdlib.String.make 1 nextchar);
                self.state <- Quote nextchar
              )
              else if self.whitespace_split then (
                self.token <- Some (Stdlib.String.make 1 nextchar);
                self.state <- A
              )
              else (
                self.token <- Some (Stdlib.String.make 1 nextchar);
                if str_opt_bool self.token || (self.posix && !quoted) then
                  break := true
                else
                  ()
              )
          )
        | Quote state -> (
            quoted := true;
            match nextchar with
            | None ->
              if Option.is_none nextchar then
                if self.debug >= 2 then
                  Format.printf "shlex: I see EOF in quotes state\n";
              raise (Exn.ValueError "No closing quotation")
            | Some nextchar ->
              let nextchar_in s = Stdlib.String.exists Stdlib.(Char.equal nextchar) s in
              if nextchar = state then (
                if not self.posix then (
                  self.token <- (match self.token with Some token -> Some (token^Stdlib.String.make 1 nextchar) | None -> None);
                  self.state <- BaseState;
                  break := true
                )
                else
                  self.state <- A
              )
              else if self.posix && nextchar_in self.escape && Stdlib.String.exists (Char.equal state) self.escapedquotes then (
                escapedstate := Quote state;
                self.state <- Escape nextchar
              )
              else
                self.token <- match self.token with Some token -> Some (token^Stdlib.String.make 1 nextchar) | None -> None
          )
        | Escape state -> (
            match nextchar with
            | None ->
              if self.debug >= 2 then
                Format.printf "shlex: I see EOF in escape state\n";
              raise (Exn.ValueError "No escaped character")
            | Some nextchar ->
              if (match !escapedstate with Quote escapedstate -> nextchar <> escapedstate | _ -> false)
              && nextchar <> state
              then
                self.token <- (match self.token with Some token -> Some (token^Stdlib.String.make 1 state) | _ -> None);
              self.token <- (match self.token with Some token -> Some (token^Stdlib.String.make 1 nextchar) | None -> None);
              self.state <- !escapedstate
          )
        | A | C ->
          match nextchar with
          | None -> self.state <- NoState; break := true
          | Some nextchar ->
            let nextchar_in s = Stdlib.String.exists Stdlib.(Char.equal nextchar) s in
            if nextchar_in self.whitespace then (
              if self.debug >= 2 then
                Format.printf "shlex: I see whitespace in word state\n";
              self.state <- BaseState;
              if str_opt_bool self.token || (self.posix && !quoted) then
                break := true
              else
                ()
            )
            else if nextchar_in self.commenters then (
              while self.instream_idx < Stdlib.String.length self.instream && Stdlib.String.get self.instream self.instream_idx <> '\n' do
                self.instream_idx <- self.instream_idx + 1
              done;
              if self.instream_idx < Stdlib.String.length self.instream then self.instream_idx <- self.instream_idx + 1;
              self.lineno <- self.lineno + 1;
              if self.posix then (
                self.state <- BaseState;
                if str_opt_bool self.token || (self.posix && !quoted) then
                  break := true
                else
                  ()
              )
            )
            else if self.state = C then (
              if nextchar_in self.punctuation_chars then
                self.token <- (match self.token with Some token -> Some (token^Stdlib.String.make 1 nextchar) | None -> None)
              else (
                if nextchar_in self.whitespace |> not then
                  self.pushback_chars <- Some (nextchar::(denone self.pushback_chars));
                self.state <- BaseState;
                break := true
              )
            )
            else if self.posix && nextchar_in self.quotes then
              self.state <- Quote nextchar
            else if self.posix && nextchar_in self.escape then (
              escapedstate := A;
              self.state <- Escape nextchar
            )
            else if (nextchar_in self.wordchars || nextchar_in self.quotes || (self.whitespace_split && nextchar_in self.punctuation_chars |> not)) then
              self.token <- (match self.token with Some token -> Some (token^Stdlib.String.make 1 nextchar) | None -> None)
            else (
              if Str.bool self.punctuation_chars then
                self.pushback_chars <- Some (nextchar::(denone self.pushback_chars))
              else
                self.pushback <- Stdlib.String.make 1 nextchar::self.pushback;
              if self.debug >= 2 then
                Format.printf "shlex: I see punctuation in word state\n";
              self.state <- BaseState;
              if str_opt_bool self.token || (self.posix && !quoted) then
                break := true
              else
                ()
            )
      done;
      let result = self.token in
      let () = self.token <- Some "" in
      let result =
        if self.posix && not !quoted && Option.equal Stdlib.String.equal result (Some "")
        then None
        else result
      in
      if self.debug > 1 then (
        match result with
        | None | Some "" -> Format.printf "shlex: raw token=EOF\n"
        | Some result -> Format.printf "shlex: raw token=%S\n" result
      );
      result

    let error_leader infile lineno (fmt: Format.formatter) (self: t) : unit =
      let infile =
        match infile with
        | Some infile -> Some infile
        | None -> self.infile
      in
      let lineno =
        match lineno with
        | Some lineno -> lineno
        | None -> self.lineno
      in
      Format.fprintf fmt "%a, line %d: " Path.pp (denone infile) lineno

    let next (self: t) : string option =
      let token = get_token self in
      if token = self.eof then None
      else token

    let to_list (self: t) : string list =
      let rec aux (acc: string list) : string list =
        match next self with
        | None -> Stdlib.List.rev acc
        | Some token -> aux (token::acc)
      in
      aux []
  end)


let split ?(comments: bool=false) ?(posix: bool=true) (s: string) : string list =
  let lex = Shlex.make ~posix s in
  let lex = {lex with whitespace_split = true} in
  let lex =
    if not comments then
      {lex with commenters = ""}
    else
      lex
  in
  Shlex.to_list lex

let quote (s: string) : string =
  if not (Str.bool s) then
    "''"
  else
    let safe_chars = "%+,-./0123456789:=@ABCDEFGHIJKLMNOPQRSTUVWXYZ_abcdefghijklmnopqrstuvwxyz" in
    if Stdlib.String.for_all (fun c -> Stdlib.String.exists (Char.equal c) safe_chars) s then
      s
    else
      "'" ^ (Re.replace_string (Re.compile (Re.char '\'')) ~by:"'\"'\"'" s) ^ "'"

let join (split_command : string list) =
  Stdlib.String.concat " " (Stdlib.List.map quote split_command)

