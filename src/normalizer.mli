(* normalizer.mli

   Owner: Teju (primary), Meira (secondary)

   Normalizes raw player input: case, accents, punctuation, plurals.

   This normalizer is used on both the player's input and the answers in the
   same form. *)

val normalize : string -> string
(** [normalize s] returns a standard form of [s] according to the following
    guidelines:
    - ASCII letters are lowercased.
    - Latin letters with accents or other marks (UTF-8, U+00C0 to U+017F, e.g.
      "é", "Ñ", "Š", "ł", "œ") become plain ASCII ("e", "n", "s", "l", "oe").
    - Dashes (e.g. "–", "—") and special spaces (e.g. the non-breaking space)
      become spaces; curly apostrophes are removed like ['].
    - Other non-ASCII characters are dropped.
    - Apostrophes and periods are removed (ex. "O'Neill" -> "oneill", "U.S.A."
      -> "usa").
    - Symbols that change what an answer means are spelled out as words, so they
      are never lost: ["&"] -> "and", ["+"] -> "plus", ["#"] -> "sharp", ["@"]
      -> "at", ["%"] -> "percent", ["$"] -> "dollar", the euro, pound, yen, cent
      and degree signs -> "euro", "pound", "yen", "cent", "degree" (ex. "C++" ->
      "c plus plus", "C#" -> "c sharp", so neither equals "C").
    - Every other non-letter, non-digit character becomes a space.
    - Multiple consecutive spaces collapse to one, with no leading or trailing
      space.
    - A leading "the", "a" or "an" is dropped if more words follow.
    - The last word is made singular by [singularize].

    Returns [""] for input with no letters or digits. *)

val singularize : string -> string
(** [singularize w] strips a simple English plural ending from one lowercase
    word: "ies" -> "y" ("berries" -> "berry"); "es" after ch, sh, x, z or ss
    ("boxes" -> "box"); otherwise a final "s". A final "ie" also becomes "y"
    ("cookie" -> "cooky"), so that a word and its plural always agree ("cookies"
    -> "cooky"). Words of 3 letters or fewer, and words ending in "ss", "us" or
    "is" ("glass", "cactus", "paris"), are left unchanged. *)
