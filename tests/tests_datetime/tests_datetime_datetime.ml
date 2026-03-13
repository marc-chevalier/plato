[@@@warning "@A"]

open OUnit2

open Plato.Datetime

let test_make_fail : test =
  let test_cases = [
    0, 0, 0, 0, 0, 0, 0, "Year must be in 1..9999";
    1912, 0, 0, 0, 0, 0, 0, "month must be in 1..12";
    1912, 6, 0, 0, 0, 0, 0, "day must be in 1..30";
    1912, 6, 23, 24, 0, 0, 0, "hour must be in 0..23";
    1912, 6, 23, 9, 61, 0, 0, "minute must be in 0..59";
    1912, 6, 23, 9, 42, 62, 0, "second must be in 0..59";
    1912, 6, 23, 9, 42, 12, ~-1, "nanosecond must be in 0..999_999_999";
    1912, 6, 23, 9, 42, 12, 1_000_000_007, "nanosecond must be in 0..999_999_999";
  ]
  in
  let make_test (year, month, day, hour, minute, second, nanosecond, exn: int * int * int * int * int * int * int * string) : test =
    let case _ : unit =
      assert_raises
        (Plato.Exn.ValueError exn)
        (fun () -> Datetime.make year month day ~hour ~minute ~second ~nanosecond ())
    in
    "" >:: case
  in
  "make_fail" >::: List.map make_test test_cases

let test_make_success : test =
  let test_cases = [
    1912, 6, 23, 0, 0, 0, 0, "1912-06-23 00:00:00";
    1, 1, 1, 0, 0, 0, 0, "0001-01-01 00:00:00";
    1, 2, 3, 4, 5, 6, 0, "0001-02-03 04:05:06";
    1, 2, 3, 4, 5, 6, 7, "0001-02-03 04:05:06:000000007";
  ]
  in
  let make_test (year, month, day, hour, minute, second, nanosecond, expected: int * int * int * int * int * int * int * string) : test =
    let case _ : unit =
      assert_equal
        expected
        (Datetime.make year month day ~hour ~minute ~second ~nanosecond () |> Datetime.to_string)
        ~cmp:String.equal
        ~printer:(fun x -> x)
    in
    "" >:: case
  in
  "make_success" >::: List.map make_test test_cases

let test_isoformat : test =
  let test_cases = [
    101, 2, 3, 4, 5, 6, 0, "auto", "0101-02-03U04:05:06";
    102, 2, 3, 4, 5, 6, 0, "milliseconds", "0102-02-03U04:05:06:000";
    102, 2, 3, 4, 5, 6, 0, "microseconds", "0102-02-03U04:05:06:000000";
    103, 2, 3, 4, 5, 6, 7, "auto", "0103-02-03U04:05:06:000000007";
    104, 2, 3, 4, 5, 6, 7, "milliseconds", "0104-02-03U04:05:06:000";
    104, 2, 3, 4, 5, 6, 7, "microseconds", "0104-02-03U04:05:06:000000";
    104, 2, 3, 4, 5, 6, 7, "nanoseconds", "0104-02-03U04:05:06:000000007";
    105, 2, 3, 4, 5, 6, 7, "seconds", "0105-02-03U04:05:06";
    106, 2, 3, 4, 5, 6, 7, "minutes", "0106-02-03U04:05";
    107, 2, 3, 4, 5, 6, 7, "hours", "0107-02-03U04";
  ]
  in
  let make_test (year, month, day, hour, minute, second, nanosecond, timespec, expected: int * int * int * int * int * int * int * string * string) : test =
    let case _ : unit =
      assert_equal
        expected
        (Datetime.make year month day ~hour ~minute ~second ~nanosecond () |> Datetime.isoformat ~sep:'U' ~timespec)
        ~cmp:String.equal
        ~printer:(fun x -> x)
    in
    "" >:: case
  in
  "isoformat" >::: List.map make_test test_cases

let test_fromisoformat : test = 
  let test_cases = [
    "2025-04-08 13:11:46", 2025, 4, 8, 13, 11, 46, 0, None;
    "2025-04-08T13:11:46", 2025, 4, 8, 13, 11, 46, 0, None;
    "2025-04-08U13:11:46", 2025, 4, 8, 13, 11, 46, 0, None;
    "2025-04-08U13:11:46Z", 2025, 4, 8, 13, 11, 46, 0, Some utc;
    "2026-02-06T15:15:40.295+0000", 2026, 2, 6, 15, 15, 40, 295_000_000, Some utc;
    "2026-02-06T15:15:40.295+00:00", 2026, 2, 6, 15, 15, 40, 295_000_000, Some utc;
    "2026-02-06T15:15:40.295+04:00", 2026, 2, 6, 15, 15, 40, 295_000_000, Some (Timezone.make_tzinfo (Timedelta.make ~hours:4 ()));
    "2026-02-06T15:15:40.295-04:00", 2026, 2, 6, 15, 15, 40, 295_000_000, Some (Timezone.make_tzinfo (Timedelta.make ~hours:~-4 ()));
    "2026-03-13T13:29:17.576835Z", 2026, 3, 13, 13, 29, 17, 576_835_000, Some utc;
    "2026-03-13T13:29:17.576757835Z", 2026, 3, 13, 13, 29, 17, 576_757_835, Some utc;
  ]
  in
  let make_test (string, year, month, day, hour, minute, second, nanosecond, tzinfo: string * int * int * int * int * int * int * int * tzinfo option) : test =
    let case _ : unit =
      assert_equal
        (Datetime.make year month day ~hour ~minute ~second ~nanosecond ?tzinfo ())
        (Datetime.fromisoformat string)
        ~cmp:(fun lhs rhs -> Datetime.compare lhs rhs = 0)
        ~printer:(fun x -> Datetime.isoformat x)
    in
    string >:: case
  in
  "fromisoformat" >::: List.map make_test test_cases

let test : test =
  "datetime" >::: [
    test_make_fail;
    test_make_success;
    test_isoformat;
    test_fromisoformat;
  ]
