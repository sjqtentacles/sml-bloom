(* test.sml — tests for sml-bloom. *)

structure Tests =
struct
  open Harness

  (* "item0" .. "item(n-1)" *)
  fun items prefix n = List.tabulate (n, fn i => prefix ^ Int.toString i)

  fun insertAll bf keys = List.foldl (fn (k, b) => Bloom.insert b k) bf keys

  fun run () =
    let
      (* ---- 1. Optimal sizing ---------------------------------------- *)
      val () = section "sizing"
      val bf0 = Bloom.make 1000 0.01
      val () = checkInt "hashCount k = 7" (7, Bloom.hashCount bf0)
      val () = checkInt "capacity m = 9586" (9586, Bloom.capacity bf0)
      val () = checkInt "empty filter bitCount = 0" (0, Bloom.bitCount bf0)

      (* ---- 2. No false negatives ------------------------------------ *)
      val () = section "no-false-negatives"
      val keys = items "item" 1000
      val bf = insertAll bf0 keys
      val allMembers = List.all (fn k => Bloom.member bf k) keys
      val () = check "every inserted key is a member" allMembers
      val () = check "bitCount grew above zero" (Bloom.bitCount bf > 0)
      val () = check "bitCount within capacity"
                     (Bloom.bitCount bf <= Bloom.capacity bf)

      (* ---- 3. Measured false-positive rate -------------------------- *)
      val () = section "measured-fpr"
      val probes = items "x" 10000
      val fpCount =
        List.foldl (fn (k, acc) => if Bloom.member bf k then acc + 1 else acc)
                   0 probes
      val measured = Real.fromInt fpCount / 10000.0
      val () = check ("measured FPR < 0.02 (got "
                      ^ Real.toString measured ^ ")")
                     (measured < 0.02)

      (* ---- 4. Estimated false-positive rate ------------------------- *)
      val () = section "estimated-fpr"
      val est = Bloom.falsePositiveRate bf
      val () = check ("estimated FPR < 0.02 (got "
                      ^ Real.toString est ^ ")")
                     (est < 0.02)
      val () = check "estimated FPR is non-negative" (est >= 0.0)

      (* ---- 5. Empty-filter edge cases ------------------------------- *)
      val () = section "empty-edge"
      val () = checkBool "member of anything on empty = false"
                         (false, Bloom.member bf0 "anything")
      val () = checkBool "member of empty string on empty = false"
                         (false, Bloom.member bf0 "")
      val () = check "empty estimated FPR = 0.0"
                     (Real.== (Bloom.falsePositiveRate bf0, 0.0))

      (* ---- 6. Persistence / independence ---------------------------- *)
      val () = section "persistence"
      val bfA = Bloom.insert bf0 "alpha"
      val () = checkBool "insert returns a new filter with the key"
                         (true, Bloom.member bfA "alpha")
      val () = checkBool "original filter is unchanged by insert"
                         (false, Bloom.member bf0 "alpha")
      val bfB = Bloom.insert bfA "beta"
      val () = check "second insert keeps first key"
                     (Bloom.member bfB "alpha" andalso Bloom.member bfB "beta")

      (* ---- 7. union / intersect ------------------------------------- *)
      val () = section "union-intersect"
      val small = Bloom.make 100 0.01
      val u1 = insertAll small ["a", "b", "c"]
      val u2 = insertAll small ["c", "d", "e"]
      val uU = Bloom.union (u1, u2)
      val () = check "union has all keys of both"
                     (List.all (fn k => Bloom.member uU k) ["a","b","c","d","e"])
      val uI = Bloom.intersect (u1, u2)
      val () = check "intersect has the common key" (Bloom.member uI "c")
      val () = checkRaises "union of mismatched filters raises"
                 (fn () => Bloom.union (small, Bloom.make 200 0.01))

      (* ---- 8. approxCount ------------------------------------------- *)
      val () = section "approxCount"
      val bfCount = insertAll (Bloom.make 1000 0.01) (items "k" 500)
      val est = Bloom.approxCount bfCount
      val () = check ("approxCount near 500 (got " ^ Real.toString est ^ ")")
                     (Real.abs (est - 500.0) < 50.0)
      val () = check "approxCount of empty is ~0"
                     (Real.abs (Bloom.approxCount small) < 1.0)

      (* ---- 9. toBytes / fromBytes ----------------------------------- *)
      val () = section "serialization"
      val ser = Bloom.toBytes bfCount
      val () = check "round-trips to same membership"
                 (case Bloom.fromBytes ser of
                      SOME bf' =>
                        Bloom.capacity bf' = Bloom.capacity bfCount
                        andalso Bloom.hashCount bf' = Bloom.hashCount bfCount
                        andalso Bloom.bitCount bf' = Bloom.bitCount bfCount
                        andalso List.all (fn k => Bloom.member bf' k) (items "k" 500)
                    | NONE => false)
      val () = checkBool "fromBytes rejects garbage"
                 (true, not (isSome (Bloom.fromBytes "zzz")))
      val () = checkBool "fromBytes rejects wrong tag"
                 (true, not (isSome (Bloom.fromBytes (Base16.encode "XXXX"))))

      (* ---- 10. counting Bloom (delete) ------------------------------ *)
      val () = section "counting"
      val cf0 = Bloom.makeCounting 100 0.01
      val cf1 = Bloom.insertC (Bloom.insertC cf0 "x") "y"
      val () = check "counting members present"
                     (Bloom.memberC cf1 "x" andalso Bloom.memberC cf1 "y")
      val cf2 = Bloom.deleteC cf1 "x"
      val () = checkBool "deleted key is gone" (false, Bloom.memberC cf2 "x")
      val () = checkBool "other key survives delete" (true, Bloom.memberC cf2 "y")
      val () = checkInt "countSum after delete equals one insert"
                        (Bloom.hashCountC cf0, Bloom.countSumC cf2)

      (* ---- 11. fromBytes limits ------------------------------------- *)
      val () = section "fromBytes-limits"
      fun rejects f s = not (isSome (f s)) handle _ => false
      val () = check "index 0xFFFFFFFF is NONE"
                 (rejects Bloom.fromBytes "424c4d310000000800000001ffffffff")
      val () = check "m = 2^31 is NONE"
                 (rejects Bloom.fromBytes "424c4d318000000000000001")
      val () = check "k = 2^31 is NONE"
                 (rejects Bloom.fromBytes "424c4d310000000880000000")
      val () = check "m = 2^31 - 1 is NONE"
                 (rejects Bloom.fromBytes "424c4d317fffffff00000001")
      val () = check "k = 2^31 - 1 is NONE"
                 (rejects Bloom.fromBytes "424c4d31000000017fffffff")
      val () = check "k = 1101 is NONE"
                 (rejects Bloom.fromBytes "424c4d31000000010000044d")
      val () = check "k = 1100 is accepted"
                 (isSome (Bloom.fromBytes "424c4d31000000010000044c"))
      val () = check "index = m is NONE"
                 (rejects Bloom.fromBytes "424c4d31000000080000000100000008")
      val () = check "fromBytesMax accepts m = maxBits"
                 (isSome (Bloom.fromBytesMax { maxBits = 8 }
                            "424c4d31000000080000000100000007"))
      val () = check "fromBytesMax rejects m > maxBits"
                 (rejects (Bloom.fromBytesMax { maxBits = 7 })
                            "424c4d31000000080000000100000007")

      (* ---- 12. oversized filters ------------------------------------ *)
      val () = section "oversized"
      fun raisesSize f = (ignore (f ()); false) handle Size => true | _ => false
      val () = check "make 250000000 0.01 raises Size"
                 (raisesSize (fn () => Bloom.make 250000000 0.01))
      val () = check "make 224044922 0.01 raises Size"
                 (raisesSize (fn () => Bloom.make 224044922 0.01))

      (* ---- 13. more than 256 hash functions ------------------------- *)
      val () = section "k-above-256"
      (* m = 384, k = 266. The bits below are the distinct values of
         SHA-256(prefix ^ "a") mod 384, computed independently; repeating
         functions 0-9 as 256-265 would give 189. *)
      val wide = Bloom.insert (Bloom.make 1 1E~80) "a"
      val () = checkInt "hashCount k = 266" (266, Bloom.hashCount wide)
      val () = checkInt "functions 256.. set new bits" (194, Bloom.bitCount wide)
      val () = check "key is still a member" (Bloom.member wide "a")

      (* ---- 14. empty estimate --------------------------------------- *)
      val () = section "approxCount-empty"
      val zero = Bloom.approxCount small
      val () = check "approxCount of empty is positive zero"
                 (Real.== (zero, 0.0) andalso not (Real.signBit zero))
    in
      Harness.run ()
    end
end
