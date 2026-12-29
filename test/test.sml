(* Tests for sml-fuzzy: Levenshtein and Damerau (OSA) edit distances, the
   normalized similarity ratio, deterministic best-first ranking, the BK-tree
   index, and classic American Soundex (Knuth, TAOCP vol. 3 vectors). *)

structure FuzzyTests =
struct
  open Harness

  (* Portable stable insertion sort of strings, ascending. Used only to make
     set-membership assertions order-independent. *)
  fun sortStr xs =
    let
      fun insert (x, []) = [x]
        | insert (x, y :: ys) = if x <= y then x :: y :: ys else y :: insert (x, ys)
    in
      foldr insert [] xs
    end

  fun run () =
    let
      val () = section "Levenshtein"
      val () = checkInt "kitten/sitting" (3, Fuzzy.levenshtein ("kitten", "sitting"))
      val () = checkInt "flaw/lawn" (2, Fuzzy.levenshtein ("flaw", "lawn"))
      val () = checkInt "empty/abc" (3, Fuzzy.levenshtein ("", "abc"))
      val () = checkInt "abc/empty" (3, Fuzzy.levenshtein ("abc", ""))
      val () = checkInt "identical" (0, Fuzzy.levenshtein ("same", "same"))
      val () = checkInt "both empty" (0, Fuzzy.levenshtein ("", ""))
      val () = checkInt "single substitution" (1, Fuzzy.levenshtein ("cat", "cot"))

      val () = section "Damerau (adjacent transposition)"
      val () = checkInt "ca/ac transposition" (1, Fuzzy.damerau ("ca", "ac"))
      val () = checkInt "levenshtein ca/ac is 2" (2, Fuzzy.levenshtein ("ca", "ac"))
      val () = checkInt "damerau identical" (0, Fuzzy.damerau ("abc", "abc"))
      val () = checkInt "damerau empty/abc" (3, Fuzzy.damerau ("", "abc"))
      val () = checkInt "damerau kitten/sitting" (3, Fuzzy.damerau ("kitten", "sitting"))

      val () = section "Ratio"
      val () = check "identical is 1.0" (Real.== (Fuzzy.ratio ("abc", "abc"), 1.0))
      val () = check "both empty is 1.0" (Real.== (Fuzzy.ratio ("", ""), 1.0))
      val () = check "disjoint is 0.0" (Real.== (Fuzzy.ratio ("abc", "xyz"), 0.0))
      val () = check "kitten/sitting ~ 0.571"
                 (Real.abs (Fuzzy.ratio ("kitten", "sitting") - (4.0 / 7.0)) < 1.0E~9)
      val () = check "ratio in [0,1]"
                 (let val r = Fuzzy.ratio ("flaw", "lawn")
                  in r >= 0.0 andalso r <= 1.0 end)

      val () = section "Jaro / Jaro-Winkler (canonical vectors, eps 1e-3)"
      val eps = 1.0E~3
      fun nearReal name (expected, actual) =
        check name (Real.abs (expected - actual) < eps)
      val () = nearReal "jaro MARTHA/MARHTA ~ 0.944"
                 (0.944, Fuzzy.jaro ("MARTHA", "MARHTA"))
      val () = nearReal "jaroWinkler MARTHA/MARHTA ~ 0.961"
                 (0.961, Fuzzy.jaroWinkler ("MARTHA", "MARHTA"))
      val () = nearReal "jaro DWAYNE/DUANE ~ 0.822"
                 (0.822, Fuzzy.jaro ("DWAYNE", "DUANE"))
      val () = nearReal "jaroWinkler DWAYNE/DUANE ~ 0.840"
                 (0.840, Fuzzy.jaroWinkler ("DWAYNE", "DUANE"))
      val () = nearReal "jaro DIXON/DICKSONX ~ 0.767"
                 (0.767, Fuzzy.jaro ("DIXON", "DICKSONX"))
      val () = nearReal "jaroWinkler DIXON/DICKSONX ~ 0.813"
                 (0.813, Fuzzy.jaroWinkler ("DIXON", "DICKSONX"))
      val () = nearReal "jaroWinkler identical is 1.0"
                 (1.0, Fuzzy.jaroWinkler ("hello", "hello"))
      val () = nearReal "jaroWinkler against empty is 0.0"
                 (0.0, Fuzzy.jaroWinkler ("hello", ""))
      val () = nearReal "jaro both empty is 1.0"
                 (1.0, Fuzzy.jaro ("", ""))
      val () = check "jaro in [0,1] for DWAYNE/DUANE"
                 (let val r = Fuzzy.jaro ("DWAYNE", "DUANE")
                  in r >= 0.0 andalso r <= 1.0 end)
      val () = check "jaroWinkler >= jaro (prefix boost)"
                 (Fuzzy.jaroWinkler ("MARTHA", "MARHTA")
                  >= Fuzzy.jaro ("MARTHA", "MARHTA"))

      val () = section "Rank"
      val ranked = Fuzzy.rank
                     { query = "kitten"
                     , candidates = ["sitting", "mitten", "kitten", "dog"] }
      val () = checkStringList "ranked order"
                 (["kitten", "mitten", "sitting", "dog"], map #1 ranked)
      val () = check "best is exact match (ratio 1.0)"
                 (Real.== (#2 (hd ranked), 1.0))
      val () = checkString "best word" ("kitten", #1 (hd ranked))
      val () = check "ranks descending"
                 (let val rs = map #2 ranked
                  in ListPair.all (fn (a, b) => a >= b) (rs, tl rs @ [0.0]) end)
      (* Deterministic tie-break: equal ratios keep input order. *)
      val tie = Fuzzy.rank { query = "aa", candidates = ["xx", "yy", "zz"] }
      val () = checkStringList "tie-break preserves input order"
                 (["xx", "yy", "zz"], map #1 tie)

      val () = section "BK-tree"
      val dict = ["book", "books", "boo", "cook", "cake", "cape", "boon", "back"]
      val tree = foldl (fn (w, t) => Fuzzy.BKTree.insert t w) Fuzzy.BKTree.empty dict
      val () = checkStringList "within distance 1 of book"
                 (["boo", "book", "books", "boon", "cook"],
                  sortStr (Fuzzy.BKTree.search tree "book" 1))
      val () = checkStringList "distance 0 finds exact only"
                 (["book"], Fuzzy.BKTree.search tree "book" 0)
      val () = check "missing word at distance 0 finds nothing"
                 (null (Fuzzy.BKTree.search tree "zzz" 0))
      val () = check "empty tree finds nothing"
                 (null (Fuzzy.BKTree.search Fuzzy.BKTree.empty "anything" 5))
      val () = check "every result is within distance"
                 (List.all (fn w => Fuzzy.levenshtein ("cake", w) <= 2)
                    (Fuzzy.BKTree.search tree "cake" 2))

      val () = section "Soundex (Knuth TAOCP vol. 3)"
      val () = checkString "Robert" ("R163", Fuzzy.soundex "Robert")
      val () = checkString "Rupert" ("R163", Fuzzy.soundex "Rupert")
      val () = checkString "Rubin" ("R150", Fuzzy.soundex "Rubin")
      val () = checkString "Ashcraft" ("A261", Fuzzy.soundex "Ashcraft")
      val () = checkString "Tymczak" ("T522", Fuzzy.soundex "Tymczak")
      val () = checkString "Honeyman" ("H555", Fuzzy.soundex "Honeyman")
      val () = checkString "Robert/Rupert agree"
                 (Fuzzy.soundex "Robert", Fuzzy.soundex "Rupert")

      val () = section "Long strings"
      (* The full matrix for these has more than 2^31 cells. *)
      fun rep (c, n) = CharVector.tabulate (n, fn _ => c)
      val long = rep (#"a", 46340)
      fun dist f = Int.toString (f ()) handle Overflow => "Overflow" | Size => "Size"
      val () = checkString "levenshtein of equal long strings"
                 ("0", dist (fn () => Fuzzy.levenshtein (long, long)))
      val () = checkString "levenshtein, long common prefix and suffix"
                 ("3", dist (fn () => Fuzzy.levenshtein (long ^ "kitten" ^ long, long ^ "sitting" ^ long)))
      val () = checkString "damerau, long common prefix and suffix"
                 ("1", dist (fn () => Fuzzy.damerau (long ^ "xy" ^ long, long ^ "yx" ^ long)))
      val () = checkString "one string is a prefix of the other"
                 ("5", dist (fn () => Fuzzy.levenshtein (long, long ^ "bbbbb")))

      val () = section "Edit distance agrees with the recursive definition"
      fun slow transpose (a, b) =
        let
          fun ch (s, i) = String.sub (s, i - 1)
          fun d (i, 0) = i
            | d (0, j) = j
            | d (i, j) =
                let
                  val c = if ch (a, i) = ch (b, j) then 0 else 1
                  val v = Int.min (d (i - 1, j - 1) + c,
                                   Int.min (d (i - 1, j) + 1, d (i, j - 1) + 1))
                in
                  if transpose andalso i > 1 andalso j > 1
                     andalso ch (a, i) = ch (b, j - 1) andalso ch (a, i - 1) = ch (b, j)
                  then Int.min (v, d (i - 2, j - 2) + 1) else v
                end
        in d (String.size a, String.size b) end
      fun words 0 = [""]
        | words n =
            let val shorter = words (n - 1)
            in "" :: List.concat (map (fn w => ["a" ^ w, "b" ^ w, "c" ^ w]) shorter) end
      val ws = words 3
      fun agrees (fast, transpose) =
        List.all (fn a => List.all (fn b => fast (a, b) = slow transpose (a, b)) ws) ws
      val () = check "levenshtein, all words up to length 3" (agrees (Fuzzy.levenshtein, false))
      val () = check "damerau, all words up to length 3" (agrees (Fuzzy.damerau, true))
    in
      ()
    end
end
