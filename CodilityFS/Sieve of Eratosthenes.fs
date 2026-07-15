namespace CodilityFS

module Sieve_of_Eratosthenes =

    /// <summary> You are given an array A consisting of N integers.
    /// For each number A[i] such that 0 ≤ i < N, we want to count the number of elements of the array that are not the divisors of A[i]. We say that these elements are non-divisors.
    /// For example, consider integer N = 5 and array A such that:
    ///     A[0] = 3
    ///     A[1] = 1
    ///     A[2] = 2
    ///     A[3] = 3
    ///     A[4] = 6
    /// For the following elements:
    ///     A[0] = 3, the non-divisors are: 2, 6,
    ///     A[1] = 1, the non-divisors are: 3, 2, 3, 6,
    ///     A[2] = 2, the non-divisors are: 3, 3, 6,
    ///     A[3] = 3, the non-divisors are: 2, 6,
    ///     A[4] = 6, there aren't any non-divisors.
    /// Write a function:
    /// class Solution { public int[] solution(int[] A); }
    /// that, given an array A consisting of N integers, returns a sequence of integers representing the amount of non-divisors.
    /// Result array should be returned as an array of integers.
    /// For example, given:
    ///     A[0] = 3
    ///     A[1] = 1
    ///     A[2] = 2
    ///     A[3] = 3
    ///     A[4] = 6
    /// the function should return [2, 4, 3, 2, 0], as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..50,000];
    /// each element of array A is an integer within the range [1..2 * N]. </summary>
    /// <param name="A">An array of integers</param>
    /// <returns>An array of integers representing the amount of non-divisors for each element in A</returns>
    let CountNonDivisors (A: int[]) : int[] =
        let n = A.Length
        let maxA = Array.max A
        let count = Array.create (maxA + 1) 0
        for i in 0 .. n - 1 do
            count.[A.[i]] <- count.[A.[i]] + 1
        let result = Array.create n 0
        for i in 0 .. n - 1 do
            let a = A.[i]
            let mutable divisorsCount = 0
            let mutable j = 1
            while j * j <= a do
                if a % j = 0 then
                    divisorsCount <- divisorsCount + count.[j]
                    if j <> a / j then
                        divisorsCount <- divisorsCount + count.[a / j]
                j <- j + 1
            result.[i] <- n - divisorsCount
        result

    /// <summary> A prime is a positive integer X that has exactly two distinct divisors: 1 and X. The first few prime integers are 2, 3, 5, 7, 11 and 13.
    /// A semiprime is a natural number that is the product of two (not necessarily distinct) prime numbers. The first few semiprimes are 4, 6, 9, 10, 14, 15, 21, 22, 25, 26.
    /// You are given two non-empty arrays P and Q, each consisting of M integers. These arrays represent queries about the number of semiprimes within specified ranges.
    /// Query K requires you to find the number of semiprimes within the range (P[K], Q[K]), where 1 ≤ P[K] ≤ Q[K] ≤ N.
    /// For example, consider an integer N = 26 and arrays P, Q such that:
    ///     P[0] = 1    Q[0] = 26
    ///     P[1] = 4    Q[1] = 10
    ///     P[2] = 16   Q[2] = 20
    /// The number of semiprimes within each of these ranges is as follows:
    /// (1, 26) is 10,
    /// (4, 10) is 4,
    /// (16, 20) is 0.
    /// Write a function:
    /// class Solution { public int[] solution(int N, int[] P, int[] Q); }
    /// that, given an integer N and two non-empty arrays P and Q consisting of M integers, returns an array consisting of M elements specifying the consecutive answers to all the queries.
    /// For example, given an integer N = 26 and arrays P, Q such that:
    ///     P[0] = 1    Q[0] = 26
    ///     P[1] = 4    Q[1] = 10
    ///     P[2] = 16   Q[2] = 20
    /// the function should return the values [10, 4, 0], as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..50,000];
    /// M is an integer within the range [1..30,000];
    /// each element of arrays P and Q is an integer within the range [1..N];
    /// P[i] ≤ Q[i]. </summary>
    /// <param name="N">An integer representing the upper limit of the range</param>
    /// <param name="P">An array of integers representing the start of the range</param>
    let CountSemiprimes (N: int) (P: int[]) (Q: int[]) : int[] =
        let isPrime = Array.create (N + 1) true
        isPrime.[0] <- false
        isPrime.[1] <- false
        for i in 2 .. int (sqrt (float N)) do
            if isPrime.[i] then
                for j in i * i .. i .. N do
                    isPrime.[j] <- false
        let semiprimeCount = Array.create (N + 1) 0
        for i in 2 .. N do
            if isPrime.[i] then
                for j in i .. N / i do
                    if isPrime.[j] then
                        let semiprime = i * j
                        if semiprime <= N then
                            semiprimeCount.[semiprime] <- 1
        let prefixSum = Array.create (N + 1) 0
        for i in 1 .. N do
            prefixSum.[i] <- prefixSum.[i - 1] + semiprimeCount.[i]
        let m = P.Length
        let result = Array.create m 0
        for k in 0 .. m - 1 do
            result.[k] <- prefixSum.[Q.[k]] - prefixSum.[P.[k] - 1]
        result