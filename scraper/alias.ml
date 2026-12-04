(* alias.ml

   Owner: Harini (primary), Roma (secondary)

   Turns Wikipedia redirect titles into alternate names (aliases) for answers.
   Pure: no network or file IO, so every rule can be tested on its own.

   Most redirects are spellings the matcher already accepts ("Ivory coast",
   "Cote d'Ivoire") or junk ("ISO 3166-1:CI", "Hey Jude (song)", "Element 1").
   An alias is only kept if it is a plausible thing to type and the matcher
   would not accept it already. *)

(** [max_words] is the most words an alias may have. Longer redirects are
    usually quotes or descriptions, e.g. "Take a sad song and make it better".
*)
let max_words = 4

(** [is_plain_char c] is [true] iff [c] is an ASCII letter, a space, or one of
    the punctuation marks ['\''], ['-'], ['.'], [','], ['/'], ['&'], ['!'].
    Digits and other symbols (e.g. [':'], ['('], ['=']) are not plain. *)
let is_plain_char (c : char) : bool =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || String.contains " '-.,/&!" c

(** [is_latin_letter_byte c] is [true] iff [c] can be part of an accented Latin
    letter such as "é", "ô" or "ñ" (U+00C0 to U+017F) in UTF-8: the first byte
    of such a letter is [0xC3], [0xC4] or [0xC5], and its second byte is between
    [0x80] and [0xBF]. *)
let is_latin_letter_byte (c : char) : bool =
  let code = Char.code c in
  (code >= 0x80 && code <= 0xBF) || code = 0xC3 || code = 0xC4 || code = 0xC5

(** [has_only_letters s] is [true] iff every character of [s] [is_plain_char] or
    is part of an accented Latin letter. So "Côte d'Ivoire" and "Naija" pass,
    but "O₂", "₂₆Fe", "O=O", "ISO 3166-1:CI", "Hey Jude (song)" and "Miṣr" do
    not. *)
let has_only_letters (s : string) : bool =
  String.for_all (fun c -> is_plain_char c || is_latin_letter_byte c) s

(** [word_count s] is the number of words in [s], where words are separated by
    one or more spaces. *)
let word_count (s : string) : int =
  List.length (List.filter (fun w -> w <> "") (String.split_on_char ' ' s))

(** [is_usable title] is [true] iff [title] could be typed as an answer: it
    [has_only_letters] (so no codes like "ISO 3166-1:CI", disambiguations like
    "Hey Jude (song)", numbers like "Element 1", or symbols like "O₂"), it has
    at most [max_words] words, and it has at least one letter after
    {!Camillion.Normalizer.normalize}. Short acronyms such as "UK" or "DRC" are
    usable. *)
let is_usable (title : string) : bool =
  has_only_letters title
  && word_count title <= max_words
  && Camillion.Normalizer.normalize title <> ""

(** [entry name aliases] is a matcher entry for an answer called [name] with
    [aliases]. The tier does not matter for matching, so it is [Sand]. *)
let entry (name : string) (aliases : string list) : Camillion.Matcher.entry =
  { name; aliases; tier = Camillion.Tier.Sand }

(** [already_accepted canonical kept candidate] is [true] iff the matcher would
    already accept [candidate] as the answer [canonical] with aliases [kept],
    e.g. because it differs only in case, accents, a leading "the", a plural, or
    a small typo. *)
let already_accepted (canonical : string) (kept : string list)
    (candidate : string) : bool =
  Camillion.Matcher.match_answer [ entry canonical kept ] candidate <> None

(** [aliases_for canonical candidates] is the aliases to keep for the answer
    [canonical], from [candidates] in order: each candidate that [is_usable] and
    is not [already_accepted] given the aliases kept before it. So of two
    candidates that the matcher treats as the same, only the first is kept. *)
let aliases_for (canonical : string) (candidates : string list) : string list =
  let rec go kept rest =
    match rest with
    | [] -> List.rev kept
    | candidate :: tail ->
        if
          is_usable candidate && not (already_accepted canonical kept candidate)
        then go (candidate :: kept) tail
        else go kept tail
  in
  go [] candidates

(** [remove_conflicts answers] is [answers] (pairs of a canonical name and its
    aliases, for one prompt) with every alias removed that some other answer in
    [answers] would also accept (by its name or one of its aliases). For
    example, "Nigeria" as an alias of Niger is removed when Nigeria is also an
    answer. This stops an alias from leading a player to a different answer.
    Order is kept. *)
let remove_conflicts (answers : (string * string list) list) :
    (string * string list) list =
  let accepted_by_other name alias =
    List.exists
      (fun (other, other_aliases) ->
        other <> name && already_accepted other other_aliases alias)
      answers
  in
  List.map
    (fun (name, aliases) ->
      (name, List.filter (fun a -> not (accepted_by_other name a)) aliases))
    answers
