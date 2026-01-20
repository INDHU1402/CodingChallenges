{-
    Find a duplicate, Space Edition™.
    We have a list of integers, where:
    1. The integers are in the range 1..n
    2. The list has a length of n + 1

    It follows that our list has at least one integer which appears at least twice.
    But it may have several duplicates, each duplicate may appear more than twice.
    Write a function which finds an integer that appears more than once in our list.
    Don't modify the input! (If there are multiple duplicates, you only need to find one of them.)
    We're going to run this function on our new, super-hip MacBook Pro With Retina Display™.
    Thing is, the damn thing came with the RAM soldered right to the motherboard,
    so we can't upgrade our RAM. So we need to optimize for space!
-}

-- BinarySearch method
-- O(nlogn) time, O(1) space
findDuplicate :: [Int] -> Int
findDuplicate xs = search 1 (length xs - 1)
  where
    search low high
      | low == high  = low
      | otherwise =
          let mid = ((low + high) `div` 2)
              count = length (filter (<= mid) xs)
          in if count > mid
                then search low mid
                else search (mid + 1) high

-- Cycle detection (More Optimal)
-- O(n) time, O(1) space
findDuplicate_ :: [Int] -> Int
findDuplicate_ xs = cycleStart
                      where
                        next i = xs !! i
                        -- Find intersection point
                        meet = go (next 0) (next (next 0))
                          where
                            go tortoise hare
                              | tortoise == hare = tortoise
                              | otherwise = go (next tortoise) (next (next hare))
                        -- Find cycle entrance (duplicate)
                        cycleStart = go2 0 meet
                          where
                            go2 a b
                              | a == b    = a
                              | otherwise = go2 (next a) (next b)