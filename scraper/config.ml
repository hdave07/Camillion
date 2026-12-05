(* The prompts the built by scraper, and where on Wikipedia each one's answers
   come from. To add a prompt, add a record to [sources]; no other code should
   need change *)

(** [extractor] describes how to find the answers on a Wikipedia page.

    Only [Table] exists for MS2. Other page layouts can be supported later by
    adding a case (ex. [Selector of string] for bullet lists,
    [Category of string] article in Wikipedia category). The compiler will then
    point to every [match] that must handle the new case. *)
type extractor =
  | Table of {
      (* [index] is which [table.wikitable] on the page holds the answers,
         counting from 0 in page order. *)
      index : int;
      (* [column] is which cell of each row holds the answer link, counting from
         0. Both [<td>] and [<th>] cells count. Header rows (rows with no
         [<td>]) are skipped. *)
      column : int;
    }

type source = {
  (* [id] uniquely identifies the prompt across all bank files. Scraped ids
     start with ["wiki-"] so they cannot clash with ids in
     [data/bank/handwritten.json]. *)
  id : string;
  (* [text] is the question shown to players. *)
  text : string;
  (* [page] is the Wikipedia page title as it appears in the URL, with
     underscores instead of spaces, e.g. ["List_of_chemical_elements"]. *)
  page : string;
  (* [extractor] says how to find the answers on [page]. *)
  extractor : extractor;
}
(** [source] is one prompt the scraper produces, and where its answers come
    from. *)

(** [table_source id text page index column] is the source with [id], [text] and
    [page] whose answers are in column [column] of wikitable [index] of [page]
    (both counting from 0). *)
let table_source (id : string) (text : string) (page : string) (index : int)
    (column : int) : source =
  { id; text; page; extractor = Table { index; column } }

(** [sources] is every prompt the scraper builds, in output order. Requires: all
    [id]s are distinct. *)
let sources : source list =
  [
    table_source "wiki-elements" "Name a chemical element"
      "List_of_chemical_elements" 0 2;
    table_source "wiki-africa" "Name a country in Africa"
      "List_of_sovereign_states_and_dependent_territories_in_Africa" 0 2;
    table_source "wiki-europe" "Name a country in Europe"
      "List_of_sovereign_states_and_dependent_territories_in_Europe" 0 2;
    table_source "wiki-beatles" "Name a song recorded by the Beatles"
      "List_of_songs_recorded_by_the_Beatles" 1 0;
    table_source "wiki-asia" "Name a country in Asia"
      "List_of_sovereign_states_and_dependent_territories_in_Asia" 0 2;
    table_source "wiki-north-america" "Name a country in North America"
      "List_of_sovereign_states_and_dependent_territories_in_North_America" 0 2;
    table_source "wiki-south-america"
      "Name a country or territory in South America"
      "List_of_sovereign_states_and_dependent_territories_in_South_America" 3 0;
    table_source "wiki-us-states" "Name a U.S. state"
      "List_of_states_and_territories_of_the_United_States" 0 0;
    table_source "wiki-us-capitals" "Name a U.S. state capital"
      "List_of_states_and_territories_of_the_United_States" 0 2;
    table_source "wiki-constellations" "Name a constellation"
      "IAU_designated_constellations" 0 0;
    table_source "wiki-pixar" "Name a Pixar film" "List_of_Pixar_films" 0 1;
    table_source "wiki-bond" "Name a James Bond film" "List_of_James_Bond_films"
      0 0;
    table_source "wiki-presidents" "Name a U.S. president"
      "List_of_presidents_of_the_United_States" 0 2;
    table_source "wiki-ghibli" "Name a Studio Ghibli film"
      "List_of_Studio_Ghibli_works" 0 1;
    table_source "wiki-mountains" "Name one of the world's highest mountains"
      "List_of_highest_mountains_on_Earth" 0 1;
    table_source "wiki-rivers" "Name a river" "List_of_rivers_by_length" 1 1;
    table_source "wiki-lakes" "Name a large lake" "List_of_lakes_by_area" 1 2;
    table_source "wiki-national-parks" "Name a U.S. national park"
      "List_of_national_parks_of_the_United_States" 0 0;
    table_source "wiki-broadway" "Name a long-running Broadway show"
      "List_of_the_longest-running_Broadway_shows" 0 2;
    table_source "wiki-state-birds" "Name a U.S. state bird"
      "List_of_U.S._state_birds" 0 1;
    table_source "wiki-currencies" "Name a currency"
      "List_of_circulating_currencies" 0 1;
    table_source "wiki-cities" "Name one of the world's largest cities"
      "List_of_largest_cities" 0 0;
    table_source "wiki-islands" "Name a large island" "List_of_largest_islands"
      1 1;
    table_source "wiki-taylor-swift" "Name a song recorded by Taylor Swift"
      "List_of_songs_recorded_by_Taylor_Swift" 1 0;
    table_source "wiki-nintendo" "Name a Nintendo video game franchise"
      "List_of_Nintendo_video_game_franchises" 0 0;
    table_source "wiki-state-flowers" "Name a U.S. state flower"
      "List_of_U.S._state_flowers" 0 1;
    table_source "wiki-nba-champions" "Name a team that has won an NBA title"
      "List_of_NBA_champions" 2 0;
    table_source "wiki-physicists" "Name a Nobel Prize-winning physicist"
      "List_of_Nobel_laureates_in_Physics" 0 2;
    table_source "wiki-christmas-movies" "Name a Christmas movie"
      "List_of_Christmas_films" 0 0;
    table_source "wiki-heritage-sites" "Name a U.S. World Heritage Site"
      "List_of_World_Heritage_Sites_in_the_United_States" 0 0;
  ]
