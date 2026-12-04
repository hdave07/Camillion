(* normalizer.ml

   Owner: Teju (primary), Meira (secondary)

   Implementation of Normalizer. *)

(* Latin letters with accents or other marks, U+00C0 to U+017F, folded to plain
   lowercase ASCII: "e" for "é", "s" for "Š", "l" for "ł", "oe" for "œ". The two
   non-letters in this range, "×" (U+00D7) and "÷" (U+00F7), become spaces.
   Index [cp - 0xC0] for code point [cp]. *)
let latin_fold =
  [|
    "a";
    "a";
    "a";
    "a";
    "a";
    "a";
    "ae";
    "c";
    (* U+00C0 *)
    "e";
    "e";
    "e";
    "e";
    "i";
    "i";
    "i";
    "i";
    (* U+00C8 *)
    "d";
    "n";
    "o";
    "o";
    "o";
    "o";
    "o";
    " ";
    (* U+00D0 *)
    "o";
    "u";
    "u";
    "u";
    "u";
    "y";
    "th";
    "ss";
    (* U+00D8 *)
    "a";
    "a";
    "a";
    "a";
    "a";
    "a";
    "ae";
    "c";
    (* U+00E0 *)
    "e";
    "e";
    "e";
    "e";
    "i";
    "i";
    "i";
    "i";
    (* U+00E8 *)
    "d";
    "n";
    "o";
    "o";
    "o";
    "o";
    "o";
    " ";
    (* U+00F0 *)
    "o";
    "u";
    "u";
    "u";
    "u";
    "y";
    "th";
    "y";
    (* U+00F8 *)
    "a";
    "a";
    "a";
    "a";
    "a";
    "a";
    "c";
    "c";
    (* U+0100 *)
    "c";
    "c";
    "c";
    "c";
    "c";
    "c";
    "d";
    "d";
    (* U+0108 *)
    "d";
    "d";
    "e";
    "e";
    "e";
    "e";
    "e";
    "e";
    (* U+0110 *)
    "e";
    "e";
    "e";
    "e";
    "g";
    "g";
    "g";
    "g";
    (* U+0118 *)
    "g";
    "g";
    "g";
    "g";
    "h";
    "h";
    "h";
    "h";
    (* U+0120 *)
    "i";
    "i";
    "i";
    "i";
    "i";
    "i";
    "i";
    "i";
    (* U+0128 *)
    "i";
    "i";
    "ij";
    "ij";
    "j";
    "j";
    "k";
    "k";
    (* U+0130 *)
    "k";
    "l";
    "l";
    "l";
    "l";
    "l";
    "l";
    "l";
    (* U+0138 *)
    "l";
    "l";
    "l";
    "n";
    "n";
    "n";
    "n";
    "n";
    (* U+0140 *)
    "n";
    "n";
    "n";
    "n";
    "o";
    "o";
    "o";
    "o";
    (* U+0148 *)
    "o";
    "o";
    "oe";
    "oe";
    "r";
    "r";
    "r";
    "r";
    (* U+0150 *)
    "r";
    "r";
    "s";
    "s";
    "s";
    "s";
    "s";
    "s";
    (* U+0158 *)
    "s";
    "s";
    "t";
    "t";
    "t";
    "t";
    "t";
    "t";
    (* U+0160 *)
    "u";
    "u";
    "u";
    "u";
    "u";
    "u";
    "u";
    "u";
    (* U+0168 *)
    "u";
    "u";
    "u";
    "u";
    "w";
    "w";
    "y";
    "y";
    (* U+0170 *)
    "y";
    "z";
    "z";
    "z";
    "z";
    "z";
    "z";
    "s";
    (* U+0178 *)
  |]

(* [utf8_2 s i] is the code point of the two-byte UTF-8 sequence starting at
   byte [i], or [None] if bytes [i] and [i + 1] are not one. *)
let utf8_2 s i =
  if i + 1 >= String.length s then None
  else
    let b0 = Char.code s.[i] and b1 = Char.code s.[i + 1] in
    if b0 land 0xE0 = 0xC0 && b1 land 0xC0 = 0x80 then
      Some (((b0 land 0x1F) lsl 6) lor (b1 land 0x3F))
    else None

(* What a three-byte character in the General Punctuation block, U+2000 to
   U+206F (UTF-8 [E2 80 xx] or [E2 81 xx]), becomes: curly apostrophes disappear
   like ['], dashes and the special spaces become a space, and anything else is
   dropped. *)
let punctuation cp =
  if cp = 0x2018 || cp = 0x2019 then ""
  else if
    (cp >= 0x2000 && cp <= 0x200A)
    || (cp >= 0x2010 && cp <= 0x2015)
    || cp = 0x202F || cp = 0x205F
  then " "
  else ""

(* ASCII symbols that change what an answer means are spelled out as words
   instead of being dropped, so "C++" and "C#" stay different from "C", and
   "50%" from "50". *)
let ascii_symbol_word = function
  | '&' -> "and"
  | '+' -> "plus"
  | '#' -> "sharp"
  | '@' -> "at"
  | '%' -> "percent"
  | '$' -> "dollar"
  | _ -> ""

(* The same for the symbols in U+00A0 to U+00BF that matter in an answer: cent,
   pound, yen and degree signs. *)
let latin1_symbol_word = function
  | 0xA2 -> Some "cent"
  | 0xA3 -> Some "pound"
  | 0xA5 -> Some "yen"
  | 0xB0 -> Some "degree"
  | _ -> None

(* Lowercase, fold accents, and map punctuation to spaces, all in one pass. *)
let clean s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      match s.[i] with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' ->
          Buffer.add_char buf (Char.lowercase_ascii s.[i]);
          go (i + 1)
      | '\'' | '.' -> go (i + 1)
      | ('&' | '+' | '#' | '@' | '%' | '$') as c ->
          Buffer.add_string buf (" " ^ ascii_symbol_word c ^ " ");
          go (i + 1)
      | '\xE2' when i + 2 < n && s.[i + 1] = '\x82' && s.[i + 2] = '\xAC' ->
          (* the euro sign, U+20AC *)
          Buffer.add_string buf " euro ";
          go (i + 3)
      | '\xE2' when i + 2 < n && (s.[i + 1] = '\x80' || s.[i + 1] = '\x81') ->
          let cp =
            0x2000
            lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
            lor (Char.code s.[i + 2] land 0x3F)
          in
          Buffer.add_string buf (punctuation cp);
          go (i + 3)
      | c when Char.code c >= 0x80 -> (
          match utf8_2 s i with
          | Some 0xA0 ->
              (* non-breaking space *)
              Buffer.add_char buf ' ';
              go (i + 2)
          | Some cp when latin1_symbol_word cp <> None ->
              let word = Option.value (latin1_symbol_word cp) ~default:"" in
              Buffer.add_string buf (" " ^ word ^ " ");
              go (i + 2)
          | Some cp when cp >= 0xC0 && cp <= 0x17F ->
              Buffer.add_string buf latin_fold.(cp - 0xC0);
              go (i + 2)
          | _ -> go (i + 1))
      | _ ->
          Buffer.add_char buf ' ';
          go (i + 1)
  in
  go 0;
  Buffer.contents buf

let ends_with ~suffix w =
  let n = String.length w and k = String.length suffix in
  n >= k && String.sub w (n - k) k = suffix

let singularize w =
  let n = String.length w in
  let chop k = String.sub w 0 (n - k) in
  if n <= 3 then w
  else if ends_with ~suffix:"ies" w && n > 4 then chop 3 ^ "y"
  else if ends_with ~suffix:"ie" w then chop 2 ^ "y"
  else if
    List.exists
      (fun suffix -> ends_with ~suffix w)
      [ "ches"; "shes"; "xes"; "zes"; "sses" ]
  then chop 2
  else if List.exists (fun suffix -> ends_with ~suffix w) [ "ss"; "us"; "is" ]
  then w
  else if ends_with ~suffix:"s" w then chop 1
  else w

let rec drop_article = function
  | ("the" | "a" | "an") :: (_ :: _ as rest) -> drop_article rest
  | words -> words

let rec map_last f = function
  | [] -> []
  | [ x ] -> [ f x ]
  | x :: rest -> x :: map_last f rest

let normalize s =
  clean s |> String.split_on_char ' '
  |> List.filter (fun w -> w <> "")
  |> drop_article |> map_last singularize |> String.concat " "
