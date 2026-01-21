{-
    Your company delivers breakfast via autonomous quadcopter drones and something mysterious has happened.
    Each breakfast delivery is assigned a unique ID, a positive integer. When one of the company's 100 drones takes off
    with a delivery, the delivery's ID is added to a list, delivery_id_confirmations.
    When the drone comes back and lands, the ID is again added to the same list.
    After breakfast this morning there were only 99 drones on the tarmac.
    One of the drones never made it back from a delivery.
    We suspect a secret agent from Amazon placed an order and stole one of our patented drones.
    To track them down, we need to find their delivery ID.
    Given the list of IDs, which contains many duplicate integers and one unique integer, find the unique integer.
    The IDs are not guaranteed to be sorted or sequential.
    Orders aren't always fulfilled in the order they were received and some deliveries get cancelled before takeoff.
-}


-- Bitwise XOR
-- O(n) time, O(1) space

import Data.Bits (xor)
import Data.List (foldl')

findUniqueXor :: [Int] -> Int
findUniqueXor = foldl' (xor) 0



-- Frequency Map
-- O(nlogn) time, O(n) space

import qualified Data.Map.Strict as M

findUniqueMap :: [Int] -> Int
findUniqueMap xs =
  fst . head . filter ((== 1) . snd) . M.toList $
    M.fromListWith (+) [(x, 1 :: Int) | x <- xs]



-- Sorting & Grouping
-- O(nlogn) time, O(n) space

import Data.List (group, sort)

findUniqueGroup :: [Int] -> Int
findUniqueGroup xs = head . head . filter . head . filter ((== 1) . length) . group . sort