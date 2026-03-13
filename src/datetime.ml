#if OCAML_VERSION >= (4, 7, 0)
type nothing = |
let compare (a: nothing) (b: nothing) : int =
  match a, b with
  | _ -> .
[@@warning "-32"]
         #else
type nothing
let compare (a: nothing) (b: nothing) : int =
  match a, b with
  | _ -> assert false
[@@warning "-32"]
                #endif

module Time_ = Time

let minyear : int = 1
let maxyear : int = 9999
let _MAXORDINAL : int = 3652059

let _DAYS_IN_MONTH : int array = [| -1; 31; 28; 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |]

let _DAYS_BEFORE_MONTH : int array =
  let a = Stdcompat.Array.make 13 ~-1 in
  let dbm = ref 0 in
  for i = 1 to 12 do
    a.(i) <- !dbm;
    dbm := _DAYS_IN_MONTH.(i) + !dbm
  done;
  a

let is_leap (year: int) : bool =
  year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0)

let days_before_year (year: int) : int =
  let y = year - 1 in
  y * 365 + y / 4 - y / 100 + y / 400

let days_in_month (year: int) (month: int) : int =
  assert (1 <= month && month <= 12);
  if month == 2 && is_leap year then
    29
  else
    _DAYS_IN_MONTH.(month)

let days_before_month (year: int) (month: int) : int =
  assert (1 <= month && month <= 12);
  _DAYS_BEFORE_MONTH.(month) + (if month > 2 && is_leap year then 1 else 0)

let ymd2ord (year: int) (month: int) (day: int) : int =
  assert (1 <= month && month <= 12);
  let dim = days_in_month year month in
  assert (1 <= day && day <= dim);
  days_before_year year + days_before_month year month + day

let di400y = days_before_year 401
let di100y = days_before_year 101
let di4y   = days_before_year 5

let () = assert (di4y = 4 * 365 + 1)
let () = assert (di400y == 4 * di100y + 1)
let () = assert (di100y == 25 * di4y - 1)

let divmod (a: int) (b: int) : int * int =
  let q = a / b in
  let r = a mod b in
  if (b >= 0) = (r >= 0) then
    q, r
  else
    q - 1, r + b

let ord2ymd (n: int) : int * int * int =
  let n = n - 1 in
  let n400, n = divmod n di400y in
  let year = n400 * 400 + 1 in
  let n100, n = divmod n di100y in
  let n4, n = divmod n di4y in
  let n1, n = divmod n 365 in
  let year = year + n100 * 100 + n4 * 4 + n1 in
  if n1 = 4 || n100 = 4 then
    let () = assert (n = 0) in
    year - 1, 12, 31
  else
    let leapyear = n1 = 3 && (n4 <> 24 || n100 = 3) in
    let () = assert (leapyear = is_leap year) in
    let month = (n + 50) lsr 5 in
    let preceding = _DAYS_BEFORE_MONTH.(month) + (if month > 2 && leapyear then 1 else 0) in
    let month, preceding =
      if preceding > n then
        let month = month - 1 in
        let preceding = preceding - _DAYS_IN_MONTH.(month) + (if month = 2 && leapyear then 1 else 0) in  
        month, preceding
      else
        month, preceding
    in
    let n = n - preceding in
    let () = assert (0 <= n && n < days_in_month year month) in
    year, month, n+1


let _MONTHNAMES : string array = [| ""; "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
let _DAYNAMES : string array = [| ""; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" |]

let build_struct_time (y: int) (m: int) (d: int) (hh: int) (mm: int) (ss: int) (dstflag: int) : Time.struct_time =
  let wday = ((ymd2ord y m d) + 6) mod 7 in
  let dnum = days_before_month y m + d in
  {
    tm_sec = ss;
    tm_min = mm;
    tm_hour = hh;
    tm_mday = d;
    tm_mon = m;
    tm_year = y;
    tm_wday = wday;
    tm_yday = dnum;
    tm_isdst = dstflag;
  }

let format_time (fmt: Format.formatter) ?(timespec: string = "auto") (hh: int) (mm: int) (ss: int) (ns: int) : unit =
  let timespec, ns =
    if timespec = "auto" then
      begin (if ns = 0 then "seconds" else "nanoseconds"), ns end
    else if timespec = "microseconds" then
      timespec, ns / 1_000
    else if timespec = "milliseconds" then
      timespec, ns / 1_000_000
    else
      timespec, ns
  in
  if timespec = "hours" then
    Format.fprintf fmt "%02d" hh
  else if timespec = "minutes" then
    Format.fprintf fmt "%02d:%02d" hh mm
  else if timespec = "seconds" then
    Format.fprintf fmt "%02d:%02d:%02d" hh mm ss
  else if timespec = "milliseconds" then
    Format.fprintf fmt "%02d:%02d:%02d:%03d" hh mm ss ns
  else if timespec = "microseconds" then
    Format.fprintf fmt "%02d:%02d:%02d:%06d" hh mm ss ns
  else if timespec = "nanoseconds" then
    Format.fprintf fmt "%02d:%02d:%02d:%09d" hh mm ss ns
  else
    raise (Exn.ValueError "Unknown timespec value")

let parse_isoformat_date (dtstr: string) : int * int * int =
  let year = Str.slice ~start:0 ~stop:4 dtstr |> int_of_string in
  if Str.at dtstr 4 <> "-" then
    raise (Exn.ValueError("Invalid date separator: " ^ (Str.at dtstr 4)));
  let month = Str.slice ~start:5 ~stop:7 dtstr |> int_of_string in
  if Str.at dtstr 7 <> "-" then
    raise (Exn.ValueError("Invalid date separator"));
  let day = Str.slice ~start:8 ~stop:10 dtstr |> int_of_string in
  year, month, day

let parse_hh_mm_ss_ff (tstr: string) : int * int * int * int =
  let len_str : int = Str.len tstr in
  let time_comps : int array = [| 0; 0; 0; 0 |] in
  let rec f (has_sep: bool) (pos: int) (comp: int) : int =
    if len_str - pos < 2 then
      raise (Exn.ValueError "Incomplete time component");
    let () = time_comps.(comp) <- Str.slice ~start:pos ~stop:(pos + 2) tstr |> int_of_string in
    let pos = pos + 2 in
    let next_char = Str.slice ~start:pos ~stop:(pos + 1) tstr in
    let has_sep = if comp = 0 then next_char = ":" else has_sep in
    if Str.bool next_char |> not || comp >= 2 then
      pos
    else if has_sep && next_char <> ":" then
      raise (Exn.ValueError "Invalid time separator: ^ next_char")
    else
      let pos = if has_sep then pos + 1 else pos in
      f has_sep pos (comp + 1)
  in
  let pos = f false 0 0 in
  let () =
    if pos < len_str then
      if Str.at tstr pos <> "." then
        raise (Exn.ValueError "Invalid nanosecond component")
      else
        let pos = pos + 1 in
        let len_remainder = len_str - pos in
        if len_remainder = 0 || len_remainder > 9 then
          raise (Exn.ValueError "Invalid nanosecond component");
        let () = time_comps.(3) <- Str.slice ~start:pos tstr |> int_of_string in
        let rec pow (base: int) (exp: int) : int =
          if exp = 0 then 1
          else if exp = 1 then base
          else if exp mod 2 = 0 then pow (base * base) (exp / 2)
          else base * pow (base * base) (exp / 2)
        in
          time_comps.(3) <- time_comps.(3) * pow 10 (9 - len_remainder)
  in
  time_comps.(0), time_comps.(1), time_comps.(2), time_comps.(3)

let check_date_fields (year: int) (month: int) (day: int) : unit =
  if not (minyear <= year && year <= maxyear) then
    raise (Exn.ValueError (Format.asprintf "Year must be in %d..%d" minyear maxyear));
  if not (1 <= month && month <= 12) then
    raise (Exn.ValueError("month must be in 1..12"));
  let dim = days_in_month year month in
  if not (1 <= day && day <= dim) then
    raise (Exn.ValueError (Format.asprintf "day must be in 1..%d" dim))

let check_time_fields (hour: int) (minute: int) (second: int) (nanosecond: int) (fold: int): unit =
  if not (0 <= hour && hour <= 23) then
    raise (Exn.ValueError "hour must be in 0..23");
  if not (0 <= minute && minute <= 59) then 
    raise (Exn.ValueError "minute must be in 0..59");
  if not (0 <= second && second <= 59) then
    raise (Exn.ValueError "second must be in 0..59");
  if not (0 <= nanosecond && nanosecond <= 999_999_999) then
    raise (Exn.ValueError "nanosecond must be in 0..999_999_999");
  if fold <> 0 && fold <> 1 then
    raise (Exn.ValueError "fold must be either 0 or 1")

let divide_and_round (a: int) (b: int) : int =
  let q, r = divmod a b in
  let r = 2 * r in
  let greater_than_half = if b > 0 then r > b else r < b in 
  if greater_than_half || r = b && q mod 2 = 1 then
    q + 1
  else
    q


module Timedelta =
  (struct
    type t = {
      days: int;
      seconds: int;
      nanoseconds: int;
      mutable hashcode: int;
    }

    let make ?(weeks: int = 0) ?(days: int = 0) ?(hours: int = 0)
        ?(minutes: int = 0) ?(seconds: int = 0) ?(milliseconds: int = 0)
        ?(microseconds: int = 0) ?(nanoseconds: int = 0)
        ((): unit) : t =
      let s = 0 in
      let days = days + weeks * 7 in
      let seconds = seconds + minutes*60 + hours*3_600 in
      let microseconds = microseconds + milliseconds*1_000 in
      let nanoseconds = nanoseconds + microseconds*1_000 in
      let d = days in
      let days, seconds = divmod seconds (24*3_600) in
      let d = d + days in
      let s = s + seconds in
      let seconds, nanoseconds = divmod nanoseconds 1_000_000_000 in
      let days, seconds = divmod seconds (24*3_600) in
      let d = d + days in
      let s = s + seconds in
      let seconds, ns = divmod nanoseconds 1_000_000_000 in
      let s = s + seconds in
      let days, s = divmod s (24*3_600) in
      let d = d + days in
      {
        days = d;
        seconds = s;
        nanoseconds = ns;
        hashcode = ~-1;
      }

    let repr (self: t) : string =
      let args = ref [] in
      if self.days <> 0 then
        args := (Format.asprintf "days=%d"  self.days)::!args;
      if self.seconds <> 0 then
        args := (Format.asprintf "seconds=%d"  self.seconds)::!args;
      if self.nanoseconds <> 0 then
        args := (Format.asprintf "nanoseconds=%d"  self.nanoseconds)::!args;
      if !args = [] then
        args := ["0"];
      Format.asprintf "%s.%s(%s)" __MODULE__ "datetime" (Stdcompat.String.concat "" (Stdcompat.List.rev !args))

    let pp (fmt: Format.formatter) (self: t) : unit =
      let mm, ss = divmod self.seconds 60 in
      let hh, mm = divmod mm 60 in
      let () =
        if self.days <> 0 then
          let plural (fmt: Format.formatter) (n: int) : unit =
            if abs n <> 1 then Format.pp_print_string fmt "s" else Format.pp_print_string fmt  ""
          in
          Format.fprintf fmt "%d day%a, " self.days plural self.days
      in
      let () = Format.fprintf fmt "%d:%02d:%02d" hh mm ss in
      let () =
        if self.nanoseconds <> 0 then
          Format.fprintf fmt "%09d" self.nanoseconds
      in
      ()

    let to_string (self: t) : string =
      Format.asprintf "%a" pp self

    let total_seconds (self: t) : float =
      float_of_int ((self.days * 86_400 + self.seconds) * 1_000_000_000 + self.nanoseconds) /. 1e9

    let days ({days; _}: t) : int =
      days

    let seconds ({seconds; _}: t) : int =
      seconds

    let nanoseconds ({nanoseconds; _}: t) : int =
      nanoseconds

    let add (self: t) (other: t) : t =
      let days = self.days + other.days in
      let seconds = self.seconds + other.seconds in
      let nanoseconds = self.nanoseconds + other.nanoseconds in
      make ~days ~seconds ~nanoseconds ()

    let sub (self: t) (other: t) : t =
      let days = self.days - other.days in
      let seconds = self.seconds - other.seconds in
      let nanoseconds = self.nanoseconds - other.nanoseconds in
      make ~days ~seconds ~nanoseconds ()

    let neg (self: t) : t =
      let days = - self.days in
      let seconds = - self.seconds in
      let nanoseconds = - self.nanoseconds in
      make ~days ~seconds ~nanoseconds ()

    let abs (self: t) : t =
      if self.days < 0 then
        neg self
      else
        self

    let mul (self: t) (other: int) : t =
      let days = self.days  * other in
      let seconds = self.seconds  * other in
      let nanoseconds = self.nanoseconds  * other in
      make ~days ~seconds ~nanoseconds ()

    let to_nanoseconds (self: t) : int =
      ((self.days * (24*3_600) + self.seconds) * 1_000_000_000 + self.nanoseconds)

    let floordiv_t (self: t) (other: t) : int =
      to_nanoseconds self / to_nanoseconds other

    let floordiv_int (self: t) (other: int) : t =
      make ~nanoseconds:(to_nanoseconds self / other) ()

    let truediv_t (self: t) (other: t) : float =
      (to_nanoseconds self |> float_of_int) /. (to_nanoseconds other |> float_of_int)

    let truediv_int (self: t) (other: int) : t =
      make ~nanoseconds:(divide_and_round (to_nanoseconds self) other) ()

    let modulo (self: t) (other: t) : t =
      let r = to_nanoseconds self mod to_nanoseconds other in
      make ~nanoseconds:r ()

    let divmod (self: t) (other: t) : int * t =
      let q, r = divmod (to_nanoseconds self) (to_nanoseconds other) in
      q, make ~nanoseconds:r ()

    let compare (self: t) (other: t) : int =
      let c = Stdcompat.Int.compare self.days other.days in
      if c <> 0 then
        c
      else
        let c = Stdcompat.Int.compare self.seconds other.seconds in
        if c <> 0 then
          c
        else
          Stdcompat.Int.compare self.nanoseconds other.nanoseconds

    let eq (self: t) (other: t) : bool =
      compare self other = 0

    let ne (self: t) (other: t) : bool =
      compare self other <> 0

    let le (self: t) (other: t) : bool =
      compare self other <= 0

    let lt (self: t) (other: t) : bool =
      compare self other < 0

    let ge (self: t) (other: t) : bool =
      compare self other >= 0

    let gt (self: t) (other: t) : bool =
      compare self other > 0

    module Cmp =
      (struct
        let (=) = eq
        let (<>) = ne
        let (<=) = le
        let (<) = lt
        let (>=) = ge
        let (>) = gt
      end)

    let hash (self: t) : int =
      if self.hashcode = ~- 1 then
        self.hashcode <- Stdcompat.Hashtbl.hash (self.days, self.seconds, self.nanoseconds);
      self.hashcode

    let bool (self: t) : bool =
      self.days <> 0 || self.seconds <> 0 || self.nanoseconds <> 0

    let min : t = make ~days:~-999999999 ()
    let max : t = make ~days:999999999 ~hours:23 ~minutes:59 ~seconds:59 ~nanoseconds:999_999_999 ()
    let resolution : t = make ~nanoseconds:1 ()

  end)

let format_offset (off: Timedelta.t option) : string =
  match off with
  | None -> ""
  | Some off ->
    let off, sign =
      if Timedelta.days off < 0 then
        Timedelta.neg off, "-"
      else
        off, "+"
    in
    let hh, mm = Timedelta.(divmod off (make ~hours:1 ())) in
    let mm, ss = Timedelta.(divmod mm (make ~minutes:1 ())) in
    let s = Format.asprintf "%s%02d:%02d" sign hh mm in
    if Timedelta.bool ss || Timedelta.nanoseconds ss <> 0 then
      begin
        let s = Format.asprintf "%s:%02d" s ss.seconds in
        if Timedelta.nanoseconds ss <> 0 then
          Format.asprintf "%s%09d" s ss.nanoseconds
        else
          s
      end
    else
      s

let isoweek1monday (year: int) : int =
  let _THURSDAY = 3 in
  let firstday = ymd2ord year 1 1 in
  let firstweekday = (firstday + 6) mod 7 in
  let week1monday = firstday - firstweekday in
  if firstweekday > _THURSDAY then
    week1monday + 7
  else
    week1monday

module Date =
  (struct

    type t = {
      year: int;
      month: int;
      day: int;
      mutable hashcode: int;
    }

    let make (year: int) (month: int) (day: int) : t =
      let hashcode : int = ~- 1 in
      {year; month; day; hashcode}

    let fromtimestamp (t: float) : t =
      let Time.{tm_year; tm_mon; tm_mday; _} = Time.localtime t in
      make tm_year tm_mon tm_mday

    let today ((): unit) : t =
      Time.time () |> fromtimestamp

    let fromordinal (n: int) : t =
      let y, m, d = ord2ymd n in
      make y m d

    let fromisoformat(date: string) : t =
      if Str.len date <> 10 then
        raise (Exn.ValueError ("Invalid isoformat string: " ^ date));
      let y, m, d = parse_isoformat_date date in
      make y m d

    let fromisocalendar (year: int) (week: int) (day: int) : t =
      if not (minyear <= year && year <= maxyear) then
        raise (Exn.ValueError (Format.asprintf "Year is out of range: %d" year));
      if not (0 < week && week < 53) then
        begin
          let out_of_range = ref true in
          begin
            if week = 53 then
              let first_weekday = (ymd2ord year 1 1) mod 7 in
              if first_weekday = 4 || (first_weekday = 3 && is_leap year) then
                out_of_range := false
          end;
          if !out_of_range then
            raise (Exn.ValueError (Format.asprintf "Invalid week: %d" week))
        end;
      if not (0 < day && day < 8) then
        raise (Exn.ValueError (Format.asprintf "Invalid weekday: %d (range is [1, 7])" day));
      let day_offset = (week - 1) * 7 + day - 1 in
      let day_1 = isoweek1monday year in
      let ord_day = day_1 + day_offset in
      let y, m, d = ord2ymd ord_day in
      make y m d

    let repr (self: t) : string =
      Format.asprintf "%s.%s(%d, %d, %d)" __MODULE__ "date" self.year self.month self.day

    let toordinal (self: t) : int =
      ymd2ord self.year self.month self.day

    let ctime (self: t) : string =
      let weekday = (toordinal self mod 7) in
      let weekday = if weekday = 0 then 7 else weekday in
      Format.asprintf "%s %s %2d 00:00:00 %04d" _DAYNAMES.(weekday) _MONTHNAMES.(self.month) self.day self.year

    let pp (fmt: Format.formatter) (self: t) : unit =
      Format.fprintf fmt "%04d-%02d-%02d" self.year self.month self.day

    let isoformat = Format.asprintf "%a" pp
    let str = isoformat

    let year ({year; _}: t) : int =
      year

    let month ({month; _}: t) : int =
      month

    let day ({day; _}: t) : int =
      day

    let timetuple (self: t) : Time_.struct_time =
      build_struct_time self.year self.month self.day 0 0 0 ~-1

    let replace ?(year: int option) ?(month: int option) ?(day: int option) (self: t) : t =
      let year = Stdcompat.Option.value year ~default:self.year in
      let month = Stdcompat.Option.value month ~default:self.month in
      let day = Stdcompat.Option.value day ~default:self.day in
      make year month day

    let compare (self: t) (other: t) : int =
      let c = Stdcompat.Int.compare self.year other.year in
      if c <> 0 then
        c
      else
        let c = Stdcompat.Int.compare self.month other.month in
        if c <> 0 then
          c
        else
          Stdcompat.Int.compare self.day other.day

    let eq (self: t) (other: t) : bool =
      compare self other = 0

    let le (self: t) (other: t) : bool =
      compare self other <= 0

    let lt (self: t) (other: t) : bool =
      compare self other < 0

    let ge (self: t) (other: t) : bool =
      compare self other >= 0

    let gt (self: t) (other: t) : bool =
      compare self other > 0

    let hash (self: t) : int =
      if self.hashcode = ~-1 then
        self.hashcode <- Stdcompat.Hashtbl.hash (self.year, self.month, self.day);
      self.hashcode

    let add (self: t) (other: Timedelta.t) : t =
      let o = toordinal self + Timedelta.days other in
      if 0 < o && o <= _MAXORDINAL then
        fromordinal o
      else
        raise (Exn.OverflowError "Result out of range")

    let sub (self: t) (other: t) : Timedelta.t =
      let days1 = toordinal self in
      let days2 = toordinal other in
      Timedelta.make ~days:(days1-days2) ()

    let sub_delta (self: t) (other: Timedelta.t) : t =
      add self (Timedelta.make ~days:~-(other.days) ())

    let weekday (self: t) : int =
      (toordinal self + 6) mod 7

    let isoweekday (self: t) : int =
      let c = toordinal self mod 7 in
      if c <> 0 then
        c
      else
        7

    let isocalendar (self: t) : int * int * int =
      let year = self.year in
      let weed1monday = isoweek1monday year in
      let today = ymd2ord self.year self.month self.day in
      let week, day = divmod (today - weed1monday) 7 in
      if week < 0 then
        let year = year - 1 in
        let weed1monday = isoweek1monday year in
        let week, day = divmod (today - weed1monday) 7 in
        year, week + 1, day + 1
      else if week >= 52 then
        begin
          if today >= isoweek1monday (year + 1) then 
            let year = year + 1 in
            let week = 0 in
            year, week + 1, day + 1
          else 
            year, week + 1, day + 1
        end
      else
        year, week + 1, day + 1

    let min = make 1 1 1
    let max = make 9999 12 31
    let resolution = Timedelta.make ~days:1 ()

  end)

let check_utc_offset (name: string) (offset: Timedelta.t option) : unit =
  assert (name = "utcoffset" || name = "dst");
  match offset with
  | None -> ()
  | Some offset ->
    if not Timedelta.(lt (make ~days:1 () |> neg) offset && lt offset (make ~days:1 ())) then
      raise (Exn.ValueError (Format.asprintf "%s()=%s, must be strictly between -timedelta(hours=24) and timedelta(hours=24)" name (Timedelta.to_string offset)))

module TimeDatetimeTZ =
  (struct

    type datetime = {
      year: int;
      month: int;
      day: int;
      hour: int;
      minute: int;
      second: int;
      nanosecond: int;
      tzinfo: tzinfo option;
      mutable hashcode: int;
      fold: int;
    }
    and tzinfo = {
      tzname: datetime option -> string;
      utcoffset: datetime option -> Timedelta.t;
      dst: datetime option -> Timedelta.t option;
      fromutc: datetime -> datetime;
      repr: string;
    }
    type time = {
      hour: int;
      minute: int;
      second: int;
      nanosecond: int;
      tzinfo: tzinfo option;
      mutable hashcode: int;
      fold: int;
    }

    module Time =
      (struct
        type t = time

        let make ?(hour: int = 0) ?(minute: int = 0) ?(second: int = 0) ?(nanosecond: int = 0) ?(tzinfo: tzinfo option) ?(fold: int = 0) ((): unit) : t =
          check_time_fields hour minute second nanosecond fold;
          {hour; minute; second; nanosecond; tzinfo; hashcode = ~-1; fold}

        let hour ({hour; _}: t) : int =
          hour

        let minute ({minute; _}: t) : int =
          minute

        let second ({second; _}: t) : int =
          second

        let nanosecond ({nanosecond; _}: t) : int =
          nanosecond

        let tzinfo ({tzinfo; _}: t) : tzinfo option =
          tzinfo

        let fold ({fold; _}: t) : int =
          fold

        let utcoffset (self: t) : Timedelta.t option =
          match self.tzinfo with
          | None -> None
          | Some tzinfo ->
            let offset = tzinfo.utcoffset None in
            let () = check_utc_offset "utcoffset" (Some offset) in
            Some offset

        let compare ?(allow_mixed: bool = false) (self: t) (other: t) : int =
          let mytz = self.tzinfo in
          let ottz = other.tzinfo in
          let myoff, otoff, base_compare =
            if mytz == ottz then
              None, None, true
            else
              let myoff = utcoffset self in
              let otoff = utcoffset other in
              myoff, otoff, myoff = otoff
          in
          if base_compare then
            let c = Stdcompat.Int.compare self.hour other.hour in
            if c <> 0 then c
            else
              let c = Stdcompat.Int.compare self.minute other.minute in
              if c <> 0 then c
              else
                let c = Stdcompat.Int.compare self.second other.second in
                if c <> 0 then c
                else
                  Stdcompat.Int.compare self.nanosecond other.nanosecond
          else
            match myoff, otoff with
            | _, None | None, _ -> if allow_mixed then 2 else raise (Exn.TypeError "cannot compare naive and aware times")
            | Some myoff, Some otoff ->
              let myhhmm = self.hour * 60 + self.minute - Timedelta.floordiv_t myoff (Timedelta.make ~minutes:1 ()) in
              let othhmm = other.hour * 60 + other.minute - Timedelta.floordiv_t otoff ((Timedelta.make ~minutes:1 ())) in
              let c = Stdcompat.Int.compare myhhmm othhmm in
              if c <> 0 then c
              else
                let c = Stdcompat.Int.compare self.second other.second in
                if c <> 0 then c
                else
                  Stdcompat.Int.compare self.nanosecond other.nanosecond

        let eq (self: t) (other: t) : bool =
          compare self other = 0

        let le (self: t) (other: t) : bool =
          compare self other <= 0

        let lt (self: t) (other: t) : bool =
          compare self other < 0

        let ge (self: t) (other: t) : bool =
          compare self other >= 0

        let gt (self: t) (other: t) : bool =
          compare self other > 0

        let replace ?(hour: int option) ?(minute: int option) ?(second: int option)
            ?(nanosecond: int option) ?(tzinfo: tzinfo option option) ?(fold: int option) (self: t) : t =
          let hour = Stdcompat.Option.value ~default:self.hour hour in
          let minute = Stdcompat.Option.value ~default:self.minute minute in
          let second = Stdcompat.Option.value ~default:self.second second in
          let nanosecond = Stdcompat.Option.value ~default:self.nanosecond nanosecond in
          let tzinfo = match tzinfo with | None -> self.tzinfo | Some tzinfo -> tzinfo in
          let fold = Stdcompat.Option.value ~default:self.fold fold in
          make ~hour ~minute ~second ~nanosecond ?tzinfo ~fold ()

        let hash (self: t) : int =
          if self.hashcode = ~-1  then
            begin
              let t =
                if self.fold <> 0 then
                  replace ~fold:0 self
                else
                  self
              in
              let tzoff = utcoffset t in
              match tzoff with
              | None -> self.hashcode <- Stdcompat.Hashtbl.hash (self.hour, self.minute, self.second, self.nanosecond)
              | Some tzoff ->
                let a = Timedelta.(sub (make ~hours:self.hour ~minutes:self.minute ()) tzoff) in
                let b = Timedelta.(make ~hours:1 ()) in
                let h = Timedelta.floordiv_t a b in
                let m = Timedelta.modulo a b in
                assert (Timedelta.(modulo m (make ~minutes:1 ()) |> bool));
                let m = Timedelta.(floordiv_t m (make ~minutes:1 ())) in
                if 0 <= h && h < 24 then
                  self.hashcode <- Stdcompat.Hashtbl.hash (make ~hour:h ~minute:m ~second:self.second ~nanosecond:self.nanosecond ())
                else 
                  self.hashcode <- Stdcompat.Hashtbl.hash (h, m, self.second, self.nanosecond)
            end;
          self.hashcode

        let repr (self: t) : string =
          let s =
            if self.nanosecond <> 0 then
              Format.asprintf ", %d, %d" self.second self.nanosecond
            else if self.second <> 0 then
              Format.asprintf ", %d" self.second
            else
              ""
          in
          let s = Format.asprintf "%s.%s(%d, %d%s)" __MODULE__ "time" self.hour self.minute s in
          let s =
            match self.tzinfo with
            | None -> s
            | Some tzinfo ->
              assert (Str.slice ~start:~-1 s = ")");
              Format.asprintf "%s, tzinfo=%s)" (Str.slice ~stop:~-1 s) tzinfo.repr
          in
          if self.fold <> 0 then
            let () = assert (Str.slice ~start:~-1 s = ")") in
            Format.asprintf "%s, fold=1)" (Str.slice ~stop:~-1 s)
          else
            s

        let tzstr (self: t) : string =
          let off = utcoffset self in
          format_offset off

        let isoformat (fmt: Format.formatter) ?(timespec: string = "auto") (self: t) : unit =
          let () = format_time ~timespec fmt self.hour self.minute self.second self.nanosecond in
          let tz = tzstr self in
          if Str.bool tz then
            Format.pp_print_string fmt tz

        let pp (fmt: Format.formatter) (self: t) : unit = isoformat fmt self
        let to_string (self: t) : string = Format.asprintf "%a" pp self

        let isoformat ?(timespec: string = "auto") (self: t) : string =
          Format.asprintf "%a" (isoformat ~timespec) self

        let tzname ({tzinfo; _}: t) : string option =
          match tzinfo with
          | None -> None
          | Some tzinfo -> Some (tzinfo.tzname None)

        let dst ({tzinfo; _}: t) : Timedelta.t option =
          match tzinfo with
          | None -> None
          | Some tzinfo -> 
            let offset = tzinfo.dst None in
            let () = check_utc_offset "dst" offset in
            offset

        let min = make ()
        let max = make ~hour:23 ~minute:59 ~second:59 ~nanosecond:999_999_999 ()
        let resolution = Timedelta.make ~nanoseconds:1 ()

      end)

    module Datetime =
      (struct

        type t = datetime

        let make (year: int) (month: int) (day: int)
            ?(hour: int = 0) ?(minute: int = 0) ?(second: int = 0)
            ?(nanosecond: int = 0) ?(tzinfo: tzinfo option) ?(fold: int = 0) ((): unit) : t =
          let () = check_date_fields year month day in
          let () = check_time_fields hour minute second nanosecond fold in
          {
            year;
            month;
            day;
            hour;
            minute;
            second;
            nanosecond;
            tzinfo;
            hashcode = ~-1;
            fold;
          }

        let hour ({hour; _}: t) : int =
          hour

        let minute ({minute; _}: t) : int =
          minute

        let second ({second; _}: t) : int =
          second

        let nanosecond ({nanosecond; _}: t) : int =
          nanosecond

        let tzinfo ({tzinfo; _}: t) : tzinfo option =
          tzinfo

        let fold ({fold; _}: t) : int =
          fold

        let utcoffset (self: t) : Timedelta.t option =
          match self.tzinfo with
          | None -> None
          | Some tzinfo ->
            let offset = tzinfo.utcoffset (Some self) in
            let () = check_utc_offset "utcoffset" (Some offset) in
            Some offset


        let toordinal (self: t) : int =
          ymd2ord self.year self.month self.day

        let sub (self: t) (other: t) : Timedelta.t =
          let days1 = toordinal self in
          let days2 = toordinal other in
          let secs1 = self.second + self.minute*60 + self.hour*3600 in
          let secs2 = other.second + other.minute*60 + other.hour*3600 in
          let base = Timedelta.make ~days:(days1-days2) ~seconds:(secs1-secs2) ~nanoseconds:(self.nanosecond - other.nanosecond) () in
          if self.tzinfo == other.tzinfo then
            base
          else
            let myoff = utcoffset self in
            let otoff = utcoffset other in
            match myoff, otoff with
            | None, None -> base
            | None, _ | _, None -> raise (Exn.TypeError "cannot mix maive and timezone-aware time")
            | Some myoff, Some otoff ->
              if Timedelta.eq myoff otoff then
                base
              else
                Timedelta.sub (Timedelta.add base otoff)  myoff

        let replace ?(year: int option) ?(month: int option) ?(day: int option)
            ?(hour: int option) ?(minute: int option) ?(second: int option)
            ?(nanosecond: int option) ?(tzinfo: tzinfo option option) ?(fold: int option)
            (self: t) : t =
          let module Option = Stdcompat.Option in
          let year = Option.value year ~default:self.year in
          let month = Option.value month ~default:self.month in
          let day = Option.value day ~default:self.day in
          let hour = Option.value hour ~default:self.hour in
          let minute = Option.value minute ~default:self.minute in
          let second = Option.value second ~default:self.second in
          let nanosecond = Option.value nanosecond ~default:self.nanosecond in
          let tzinfo =
            match tzinfo with
            | Some tzinfo -> tzinfo
            | None -> self.tzinfo
          in
          let fold = Option.value fold ~default:self.fold in
          make year month day ~hour ~minute ~second ~nanosecond ?tzinfo ~fold ()

        let cmp ?(allow_mixed: bool = false) (self: t) (other: t) : int =
          let mytz = self.tzinfo in
          let ottz = other.tzinfo in
          let myoff, otoff, base_compare, return =
            if mytz == ottz then
              None, None, true, None
            else
              let myoff = utcoffset self in
              let otoff = utcoffset other in
              if allow_mixed then
                begin
                  if myoff <> (replace ~fold:(1 - self.fold) self |> utcoffset) then
                    myoff, otoff, true, Some 2
                  else if otoff <> (replace ~fold:(1 - self.fold) other |> utcoffset) then
                    myoff, otoff, true, Some 2
                  else
                    myoff, otoff, (match myoff, otoff with None, None -> false | Some myoff, Some otoff -> Timedelta.eq myoff otoff | Some _, None | None, Some _ -> false), None
                end
              else
                myoff, otoff, (match myoff, otoff with None, None -> false | Some myoff, Some otoff -> Timedelta.eq myoff otoff | Some _, None | None, Some _ -> false), None
          in
          match return with
          | Some return -> return
          | None -> 
            if base_compare then
              Stdcompat.compare
                (self.year, self.month, self.day, self.hour, self.minute, self.second, self.nanosecond)
                (other.year, other.month, other.day, other.hour, other.minute, other.second, other.nanosecond)
            else
              match myoff, otoff with
              | None, _ | _, None -> if allow_mixed then 2 else raise (Exn.TypeError "cannot compare naive and aware datetimes")
              | Some _, Some _ ->
                let diff = sub self other in
                if diff.days < 0 then
                  ~- 1
                else
                if Timedelta.bool diff then
                  1
                else
                  0

        let compare (self: t) (other: t) : int =
          cmp self other

        let eq (self: t) (other: t) : bool =
          compare self other = 0

        let le (self: t) (other: t) : bool =
          compare self other <= 0

        let lt (self: t) (other: t) : bool =
          compare self other < 0

        let ge (self: t) (other: t) : bool =
          compare self other >= 0

        let gt (self: t) (other: t) : bool =
          compare self other > 0

        let fromtimestamp_ (t: float) (utc: bool) (tz: tzinfo option) : t =
          let frac, t = Stdcompat.Float.modf t in
          let ns = frac *. 1e9 |> Stdcompat.Float.round |> int_of_float in
          let t, ns =
            if ns >= 1_000_000_000 then
              t +. 1., ns - 1_000_000_000
            else if ns < 0 then
              t -. 1., ns + 1_000_000_000
            else
              t, ns
          in
          let converter = if utc then Time_.gmttime else Time_.localtime in
          let tm = converter t in
          let y, m, d, hh, mm, ss, _weekday, _jday, _dst =
            tm.tm_year,
            tm.tm_mon,
            tm.tm_mday,
            tm.tm_hour,
            tm.tm_min,
            tm.tm_sec,
            tm.tm_wday,
            tm.tm_yday,
            tm.tm_isdst
          in
          let ss = min ss 59 in
          let result = make y m d ~hour:hh ~minute:mm ~second:ss ~nanosecond:ns ?tzinfo:tz () in
          match tz with
          | None ->
            let max_fold_seconds = 24 * 3600 in
            if t < float_of_int max_fold_seconds && Sys.win32 then
              result
            else
              let y, m, d, hh, mm, ss =
                let tm = converter (t -. float_of_int max_fold_seconds) in
                tm.tm_year, tm.tm_mon, tm.tm_mday, tm.tm_hour, tm.tm_min, tm.tm_sec
              in
              let probe1 = make y m d ~hour:hh ~minute:mm ~second:ss ~nanosecond:ns ?tzinfo:tz () in
              let trans = Timedelta.sub (sub result probe1) (Timedelta.make ~seconds:max_fold_seconds ()) in
              let result =
                if Timedelta.days trans < 0 then
                  let y, m, d, hh, mm, ss =
                    let tm = converter (t +. float_of_int (Timedelta.(floordiv_t trans (make ~seconds:1 ())))) in
                    tm.tm_year, tm.tm_mon, tm.tm_mday, tm.tm_hour, tm.tm_min, tm.tm_sec
                  in
                  let probe2 = make y m d ~hour:hh ~minute:mm ~second:ss ~nanosecond:ns ?tzinfo:tz () in
                  if eq probe2 result then
                    {result with fold = 1}
                  else
                    result
                else
                  result
              in
              result
          | Some tz -> tz.fromutc result

        let fromtimestamp ?(tz: tzinfo option) (t: float) : t =
          fromtimestamp_ t (Stdcompat.Option.is_some tz) tz

        let utcfromtimestamp (t: float) : t =
          fromtimestamp_ t true None

        let now ?(tz: tzinfo option) ((): unit) : t =
          let t = Time_.time () in
          fromtimestamp ?tz t

        let utcnow ((): unit) : t =
          let t = Time_.time () in
          utcfromtimestamp t

        let combine ?(tzinfo: tzinfo option) (date: Date.t) (time: Time.t) : t =
          let tzinfo =
            match tzinfo with
            | None -> time.tzinfo
            | Some _ -> tzinfo
          in
          make (Date.year date) (Date.month date) (Date.day date)
            ~hour:(Time.hour time) ~minute:(Time.minute time) ~second:(Time.second time)
            ?tzinfo ~fold:(Time.fold time)
            ()

        let add (self: t) (other: Timedelta.t) : t =
          let delta = Timedelta.make ~days:(toordinal self) ~hours:self.hour ~minutes:self.minute ~seconds:self.second ~nanoseconds:self.nanosecond () in
          let delta = Timedelta.add delta other in
          let hour, rem = divmod (Timedelta.seconds delta) 3600 in
          let minute, second = divmod rem 60 in
          if 0 < delta.days && delta.days <= _MAXORDINAL then
            combine (Date.fromordinal (Timedelta.days delta)) (Time.make ~hour ~minute ~second ~nanosecond:(Timedelta.nanoseconds delta) ?tzinfo:self.tzinfo ())
          else
            raise (Exn.OverflowError "result out of range")

        let make_timezone: ?name:string -> Timedelta.t -> tzinfo =
          let maxoffset = Timedelta.make ~hours:24 ~microseconds:~-1 () in
          let minoffset = Timedelta.neg maxoffset in
          fun ?(name: string option) (td: Timedelta.t) : tzinfo ->
            if not Timedelta.(le minoffset td && le td maxoffset) then
              raise (Exn.ValueError "offset must be a timedelta strictly between -timedelta(hours=24) and timedelta(hours=24).");
            let name_from_offset (delta: Timedelta.t) : string =
              if Timedelta.bool delta |> not then
                "UTC"
              else
                let sign, delta =
                  if Timedelta.le delta (Timedelta.make ()) then
                    "-", Timedelta.neg delta
                  else
                    "+", delta
                in
                let hours, rest = Timedelta.divmod delta (Timedelta.make ~hours:1 ()) in
                let minutes, rest = Timedelta.divmod rest (Timedelta.make ~minutes:1 ()) in
                let seconds = Timedelta.seconds rest in
                let nanoseconds = Timedelta.nanoseconds rest in
                if nanoseconds <> 0 then
                  Format.asprintf "UTC%s%02d:%02d:%02d.%09d" sign hours minutes seconds nanoseconds
                else if seconds <> 0 then
                  Format.asprintf "UTC%s%02d:%02d:%02d" sign hours minutes seconds
                else
                  Format.asprintf "UTC%s%02d:%02d" sign hours minutes
            in
            let tzname (_dt: datetime option) : string =
              match name with
              | None -> name_from_offset td
              | Some name -> name
            in
            let utcoffset (_dt: datetime option) : Timedelta.t =
              td
            in
            let dst (_dt: datetime option) : Timedelta.t option =
              None
            in
            let fromutc (dt: datetime) : datetime =
              add dt td
            in
            let repr: string =
              if Timedelta.bool td |> not then
                "datetime.timezone.utc"
              else
                match name with
                | None -> Format.asprintf "%s.%s(%s)" __MODULE__ "timezone" (Timedelta.repr td)
                | Some name -> Format.asprintf "%s.%s(%s, %s)" __MODULE__ "timezone" (Timedelta.repr td) name
            in
            {
              tzname: datetime option -> string;
              utcoffset: datetime option -> Timedelta.t;
              dst: datetime option -> Timedelta.t option;
              fromutc: datetime -> datetime;
              repr: string;
            }

        let utc_timezone: tzinfo = make_timezone (Timedelta.make ())

        let parse_isoformat_time (tstr: string) : int * int * int * int * tzinfo option * bool * bool * exn option =
          let len_str = Str.len tstr in
          if len_str < 2 then
            raise (Exn.ValueError "Isoformat time too short");
          let tz_pos =
            let p = 1 + Str.find "-" tstr in
            if p <> 0 then p else
              let p = 1 + Str.find "+" tstr in
              if p <> 0 then p else
                1 + Str.find "Z" tstr
          in
          let timestr = if tz_pos > 0 then Str.slice ~stop:(tz_pos - 1) tstr else tstr in
          let hh, mm, ss, ff = parse_hh_mm_ss_ff timestr in
          let hh, became_next_day, error_from_components =
            if hh = 24 then
              if mm = 0 && ss = 0 && ff = 0 then
                0, true, false
              else
                hh, false, true
            else
              hh, false, false
          in
          let tzi, error_from_tz =
            if tz_pos = len_str && Char.equal (Stdlib.String.get tstr (Stdlib.String.length tstr - 1)) 'Z' then
              Some utc_timezone, None
            else if tz_pos > 0 then
              let tzstr = Str.slice ~start:tz_pos tstr in
              if let l = Str.len tzstr in l = 0 || l = 1 || l = 3 then
                raise (Exn.ValueError "Malformed time zone string");
              let hours, minutes, seconds, nanoseconds = parse_hh_mm_ss_ff tzstr in
              if hours = 0 && minutes = 0 && seconds = 0 && nanoseconds = 0 then
                Some utc_timezone, None
              else
                let tzsign = if Str.at tstr (tz_pos - 1) = "-" then ~-1 else 1 in
                match
                  check_time_fields hours minutes seconds nanoseconds 0
                with
                | exception (Exn.ValueError _ as e) -> None, Some e
                | () ->
                  let td = Timedelta.make ~hours ~minutes ~seconds ~nanoseconds () in
                  Some (make_timezone (Timedelta.mul td tzsign)), None
            else
              None, None
          in
          hh, mm, ss, ff, tzi, became_next_day, error_from_components, error_from_tz

        let fromisoformat (date_string: string) : t =
          let dstr = Str.slice ~start:0 ~stop:10 date_string in
          let tstr = Str.slice ~start:11 date_string in
          let year, month, day =
            match parse_isoformat_date dstr with
            | date_components -> date_components
            | exception Exn.ValueError _ -> raise (Exn.ValueError ("Invalid isoformat string: "^date_string))
          in
          let year, month, day, hour, minute, second, nanosecond, tzinfo =
            if Str.bool tstr then
              match parse_isoformat_time tstr with
              | exception Exn.ValueError _ -> raise (Exn.ValueError ("Invalid isoformat string: "^date_string))
              | hour, minute, second, nanosecond, tzinfo, became_next_day, error_from_components, error_from_tz ->
                match error_from_tz with
                | Some e -> raise e
                | None -> if error_from_components then
                    raise (Exn.ValueError "minute, second, and microsecond must be 0 when hour is 24")
                  else
                    let year, month, day =
                      if became_next_day then
                        let days_in_month = days_in_month year month in
                        if month <= 12 && day <= days_in_month then
                          let day = day + 1 in
                          if day > days_in_month then
                            let day = 1 in
                            let month = month + 1 in
                            if month > 12 then
                              year + 1, 1, day
                            else
                              year, month, day
                          else
                            year, month, day
                        else
                          year, month, day
                      else
                        year, month, day
                    in
                    year, month, day, hour, minute, second, nanosecond, tzinfo
            else
              year, month, day, 0, 0, 0, 0, None
          in
          make year month day ~hour ~minute ~second ~nanosecond ?tzinfo ()

        let dst (self: t) : Timedelta.t option =
          match self.tzinfo with
          | None -> None
          | Some tzinfo ->
            let offset = tzinfo.dst (Some self) in
            let () = check_utc_offset "dst" offset in
            offset

        let timetuple (self: t) : Time_.struct_time =
          let dst = dst self in
          let dst =
            match dst with
            | None -> ~-1
            | Some dst when Timedelta.bool dst -> 1
            | Some _ -> ~-1
          in        
          build_struct_time self.year self.month self.day self.hour self.minute self.second dst

        let mktime (self: t) : int =
          let epoch = make 1970 1 1 () in
          let max_fold_seconds = 24 * 3600 in
          let t = Timedelta.floordiv_t (sub self epoch) (Timedelta.make ~seconds:1 ()) in
          let local u =
            let tm = Time_.localtime (float_of_int u) in
            Timedelta.floordiv_t
              (sub (make tm.tm_year tm.tm_mon tm.tm_mday ~hour:tm.tm_hour ~minute:tm.tm_min ~second:tm.tm_sec ()) epoch)
              (Timedelta.make ~seconds:1 ())
          in
          let a = local t - t in
          let u1 = t - a in
          let t1 = local u1 in
          let b, return =
            if t1 = t then
              let u2 = u1 + if self.fold = 0 then ~- max_fold_seconds else max_fold_seconds in
              let b = local u2 - u2 in
              if a = b then
                b, Some u1
              else
                b, None
            else
              let b = t1 - u1 in
              let () = assert (a <> b) in
              b, None
          in
          match return with
          | Some return -> return
          | None ->
            let u2 = t - b in
            let t2 = local u2 in
            if t2 = t then
              u2
            else if t1 = t then
              u1
            else
              (if self.fold = 0 then max else min) u1 u2

        let _EPOCH = make 1970 1 1 ~tzinfo:utc_timezone ()

        let timestamp (self: t) : float =
          match self.tzinfo with
          | None ->
            let s = mktime self |> float_of_int in
            s +. (float_of_int self.nanosecond) /. 1e9
          | Some _ -> Timedelta.total_seconds (sub self _EPOCH)

        let utctimetuple (self: t) : Time_.struct_time =
          let offset = utcoffset self in
          let self =
            match offset with
            | Some offset when Timedelta.bool offset -> add self (Timedelta.neg offset)
            | Some _ | None -> self
          in
          let y, m, d = self.year, self.month, self.day in
          let hh, mm, ss = self.hour, self.minute, self.second in
          build_struct_time y m d hh mm ss 0

        let date (self: t) : Date.t =
          Date.make self.year self.month self.day

        let time (self: t) : Time.t =
          Time.make ~hour:self.hour ~minute:self.minute ~second:self.second ~nanosecond:self.nanosecond ~fold:self.fold ()

        let timetz (self: t) : Time.t =
          Time.make ~hour:self.hour ~minute:self.minute ~second:self.second ~nanosecond:self.nanosecond ?tzinfo:self.tzinfo ~fold:self.fold ()

        let ctime (self: t) : string =
          let weekday = let w = self |> date |> Date.toordinal in if w <> 0 then w else 7 in
          Format.asprintf "%s %s %2d %02d:%02d:%02d %04d" _DAYNAMES.(weekday) _MONTHNAMES.(self.month) self.day self.hour self.minute self.second self.year

        let isoformat (fmt: Format.formatter) ?(sep: char = 'T') ?(timespec: string = "auto") (self: t) : unit =
          let () = Format.fprintf fmt "%04d-%02d-%02d%c" self.year self.month self.day sep in
          let () = format_time fmt ~timespec self.hour self.minute self.second self.nanosecond in
          let off = utcoffset self in
          let tz = format_offset off in
          if Str.bool tz then
            Format.pp_print_string fmt tz

        let pp (fmt: Format.formatter) (self: t) : unit =
          isoformat fmt ~sep:' ' self

        let to_string (self: t) : string =
          Format.asprintf "%a" pp self

        let isoformat ?(sep: char = 'T') ?(timespec: string = "auto") (self: t) : string =
          Format.asprintf "%a" (isoformat ~sep ~timespec) self

        let repr (self: t) : string =
          let l = [self.year; self.month; self.day; self.hour; self.minute; self.second; self.nanosecond] in
          let l =
            if Stdcompat.List.nth l (List.len l - 1) = 0 then
              List.slice ~stop:~-1 l
            else
              l
          in
          let l =
            if Stdcompat.List.nth l (List.len l - 1) = 0 then
              List.slice ~stop:~-1 l
            else
              l
          in
          let s = Format.asprintf "%s.%s(%s)" __MODULE__ "datetime" (Stdcompat.String.concat ", " (Stdcompat.List.map string_of_int l)) in
          match self.tzinfo with
          | Some tzinfo ->
            assert (Str.slice ~start:~-1 s = ")");
            Format.asprintf "%s, tzinfo=%s)" (Str.slice ~stop:~-1 s) (tzinfo.tzname None)
          | None ->
            if self.fold <> 0 then 
              let () = assert (Str.slice ~start:~-1 s = ")") in
              Format.asprintf "%s, fold=)" (Str.slice ~stop:~-1 s)
            else
              s

        let tzname (self: t) : string option =
          match self.tzinfo with
          | None -> None
          | Some tzinfo ->
            let name = tzinfo.tzname (Some self) in
            Some name

        let hash (self: t) : int =
          if self.hashcode = ~-1 then
            begin
              let t =
                if self.fold = 1 then
                  replace ~fold:0 self
                else
                  self
              in
              let tzoff = utcoffset t in
              match tzoff with
              | None -> self.hashcode <- Stdcompat.Hashtbl.hash (self.year, self.month, self.day, self.hour, self.minute, self.second, self.nanosecond)
              | Some tzoff ->
                let days = ymd2ord self.year self.month self.day in
                let seconds = self.hour * 3600 + self.minute * 60 + self.second in
                self.hashcode <- Stdcompat.Hashtbl.hash (Timedelta.sub (Timedelta.make ~days ~seconds ~nanoseconds:self.nanosecond ()) tzoff)
            end;
          self.hashcode

        let min = make 1 1 1 ()
        let max = make 9999 12 31 ~hour:23 ~minute:59 ~second:59 ~nanosecond:999_999_999 ()
        let resolution = Timedelta.make ~nanoseconds:1 ()

      end)
  end)

module Timezone =
  (struct
    type datetime = TimeDatetimeTZ.datetime
    type tzinfo = TimeDatetimeTZ.tzinfo = {
      tzname: datetime option -> string;
      utcoffset: datetime option -> Timedelta.t;
      dst: datetime option -> Timedelta.t option;
      fromutc: datetime -> datetime;
      repr: string;
    }

    type t = {
      offset: Timedelta.t;
      name: string option;
    }

    let maxoffset = Timedelta.make ~hours:24 ~microseconds:~-1 ()
    let minoffset = Timedelta.neg maxoffset

    let make ?(name:string option) (offset: Timedelta.t) : t =
      if not Timedelta.Cmp.(minoffset <= offset && offset <= maxoffset) then
        raise (Exn.ValueError "");
      {
        offset;
        name;
      }

    let utc = make (Timedelta.make ())

    let eq (self: t) (other: t) : bool =
      Timedelta.eq self.offset other.offset

    let hash (self: t) : int =
      Timedelta.hash self.offset

    let repr (self: t) : string =
      if self == utc then
        "Datetime.Timezone.utc"
      else
        match self.name with
        | None -> Format.asprintf "Datetime.Timezone(%s)" (Timedelta.repr self.offset)
        | Some name -> Format.asprintf "Datetime.Timezone(%s, %s)" (Timedelta.repr self.offset) name

    let dst (_: t) (_: datetime option) : Timedelta.t option =
      None

    let fromutc (self: t) (dt: datetime) : datetime =
      TimeDatetimeTZ.Datetime.add dt self.offset

    let name_from_offset (delta: Timedelta.t) : string =
      if delta |> Timedelta.bool |> not then
        "UTC"
      else
        let sign, delta =
          if Timedelta.lt delta (Timedelta.make ()) then
            "-", Timedelta.neg delta
          else
            "+", delta
        in
        let hours, rest = Timedelta.divmod delta (Timedelta.make ~hours:1 ()) in
        let minutes, rest = Timedelta.divmod rest (Timedelta.make ~minutes:1 ()) in
        let seconds = rest.seconds in
        let nanoseconds = rest.nanoseconds in
        if nanoseconds <> 0 then
          Format.asprintf "UTC%s%02d:%02d:%02d.%09d" sign hours minutes seconds nanoseconds
        else if seconds <> 0 then
          Format.asprintf "UTC%s%02d:%02d:%02d" sign hours minutes seconds
        else
          Format.asprintf "UTC%s%02d:%02d" sign hours minutes


    let tzname (self: t) (_: datetime option) : string =
      match self.name with
      | None -> name_from_offset self.offset
      | Some name -> name

    let pp (fmt: Format.formatter) (self: t) : unit =
      Format.pp_print_string fmt (tzname self None)

    let to_string (self: t) : string =
      tzname self None

    let utcoffset (self: t) (_: datetime option) : Timedelta.t =
      self.offset

    let to_tzinfo (self: t) : tzinfo =
      {
        tzname: datetime option -> string = tzname self;
        utcoffset: datetime option -> Timedelta.t = utcoffset self;
        dst: datetime option -> Timedelta.t option = dst self;
        fromutc: datetime -> datetime = fromutc self;
        repr: string = repr self;
      }

    let make_tzinfo ?(name:string option) (offset: Timedelta.t) : tzinfo =
      make ?name offset |> to_tzinfo
  end)

let utc = Timezone.(to_tzinfo utc)

type datetime = TimeDatetimeTZ.datetime
type tzinfo = TimeDatetimeTZ.tzinfo = {
  tzname: datetime option -> string;
  utcoffset: datetime option -> Timedelta.t;
  dst: datetime option -> Timedelta.t option;
  fromutc: datetime -> datetime;
  repr: string;
}
module Time = TimeDatetimeTZ.Time
module Datetime = TimeDatetimeTZ.Datetime
