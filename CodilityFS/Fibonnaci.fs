namespace CodilityFS

module Fibonnaci =

    /// <summary> The Fibonacci sequence is defined using the following recursive formula:
    /// F(0) = 0
    /// F(1) = 1
    /// F(M) = F(M - 1) + F(M - 2) if M >= 2
    /// A small frog wants to get to the other side of a river. The frog is initially located at one bank of the river (position −1) and wants to get to the other bank (position N). The frog can jump over any distance F(K), where F(K) is the K-th Fibonacci number. Luckily, there are many leaves on the river, and the frog can jump between the leaves, but only in the direction of the bank at position N.
    /// The leaves on the river are represented in an array A consisting of N integers. Consecutive elements of array A represent consecutive positions from 0 to N − 1 on the river. Array A contains only 0s and/or 1s:
    /// 0 represents a position without a leaf;
    /// 1 represents a position containing a leaf.
    /// The goal is to count the minimum number of jumps in which the frog can get to the other side of the river (from position −1 to position N). The frog can jump between positions −1 and N (the banks of the river) and every position containing a leaf.
    /// For example, consider array A such that:
    ///     A[0] = 0
    ///     A[1] = 0
    ///     A[2] = 0
    ///     A[3] = 1
    ///     A[4] = 1
    ///     A[5] = 0
    ///     A[6] = 1
    ///     A[7] = 0
    ///     A[8] = 0
    ///     A[9] = 0
    ///     A[10] = 0
    /// The frog can make three jumps of length F(5) = 5, F(3) = 2 and F(5) = 5.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given an array A consisting of N integers, returns the minimum number of jumps by which the frog can get to the other side of the river. If the frog cannot reach the other side of the river, the function should return −1.
    /// For example, given:
    ///     A[0] = 0
    ///     A[1] = 0
    ///     A[2] = 0
    ///     A[3] = 1
    ///     A[4] = 1
    ///     A[5] = 0
    ///     A[6] = 1
    ///     A[7] = 0
    ///     A[8] = 0
    ///     A[9] = 0
    ///     A[10] = 0
    /// the function should return 3, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [0..100,000];
    /// each element of array A is an integer that can have one of the following values: 0, 1. </summary>
    /// <param name="A">An array of integers representing the leaves on the river</param>
    /// <returns>The minimum number of jumps by which the frog can get to the other side of the river, or -1 if the frog cannot reach the other side</returns>
    let FibFrog (A: int[]) : int =
        let n = A.Length
        let fibs = 
            let rec fibsHelper a b =
                seq {
                    yield a
                    yield! fibsHelper b (a + b)
                }
            fibsHelper 0 1
            |> Seq.takeWhile (fun x -> x <= n + 1)
            |> Seq.toArray
        let positions = Array.append [| -1 |] (Array.append A [| 1 |])
        let reachable = Array.create (n + 2) false
        reachable.[0] <- true
        for i in 1 .. n + 1 do
            if positions.[i] = 1 then
                for f in fibs do
                    if i - f >= 0 && reachable.[i - f] then
                        reachable.[i] <- true
                        break
        if reachable.[n + 1] then
            let mutable jumps = 0
            let mutable pos = n + 1
            while pos > 0 do
                for f in fibs do
                    if pos - f >= 0 && reachable.[pos - f] then
                        pos <- pos - f
                        jumps <- jumps + 1
                        break
            jumps
        else
            -1

    /// <summary> You have to climb up a ladder. The ladder has exactly N rungs, numbered from 1 to N. With each step, you can ascend by one or two rungs. More precisely:
    /// with your first step you can stand on rung 1 or 2,
    /// if you are on rung K, you can move to rungs K + 1 or K + 2,
    /// finally you have to stand on rung N.
    /// Your task is to count the number of different ways of climbing to the top of the ladder.
    /// For example, given N = 4, you have five different ways of climbing, ascending by:
    /// 1, 1, 1 and 1 rung,
    /// 1, 1 and 2 rungs,
    /// 1, 2 and 1 rung,
    /// 2, 1 and 1 rungs, and
    /// 2 and 2 rungs.
    /// Given N = 5, you have eight different ways of climbing, ascending by:
    /// 1, 1, 1, 1 and 1 rung,
    /// 1, 1, 1 and 2 rungs,
    /// 1, 1, 2 and 1 rung,
    /// 1, 2, 1 and 1 rung,
    /// 1, 2 and 2 rungs,
    /// 2, 1, 1 and 1 rungs,
    /// 2, 1 and 2 rungs, and
    /// 2, 2 and 1 rung.
    /// The number of different ways can be very large, so it is sufficient to return the result modulo 2P, for a given integer P.
    /// Write a function:
    /// class Solution { public int[] solution(int[] A, int[] B); }
    /// that, given two non-empty arrays A and B of L integers, returns an array consisting of L integers specifying the consecutive answers; position I should contain the number of different ways of climbing the ladder with A[I] rungs modulo 2B[I].
    /// For example, given L = 5 and:
    ///     A[0] = 4   B[0] = 3
    ///     A[1] = 4   B[1] = 2
    ///     A[2] = 5   B[2] = 4
    ///     A[3] = 5   B[3] = 3
    ///     A[4] = 1   B[4] = 1
    /// the function should return the sequence [5, 1, 8, 0, 1], as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// L is an integer within the range [1..50,000];
    /// each element of array A is an integer within the range [1..L];
    /// each element of array B is an integer within the range [1..30]. </summary>
    /// <param name="A">An array of integers representing the number of rungs on the ladder</param>
    /// <param name="B">An array of integers representing the modulo values</param>
    /// <returns>An array of integers specifying the number of different ways of climbing the ladder modulo 2^B[I]</returns>
    let Ladder (A: int[]) (B: int[]) : int[] =
        let maxN = Array.max A
        let fibs = Array.create (maxN + 2) 0
        fibs.[0] <- 1
        fibs.[1] <- 1
        for i in 2 .. maxN + 1 do
            fibs.[i] <- (fibs.[i - 1] + fibs.[i - 2]) % (1 <<< 30)
        Array.init A.Length (fun i -> fibs.[A.[i] + 1] % (1 <<< B.[i]))