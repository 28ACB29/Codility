namespace CodilityFS

module Euclidean_Algorithm =

    /// <summary> Two positive integers N and M are given. Integer N represents the number of chocolates arranged in a circle, numbered from 0 to N − 1.
    /// You start to eat the chocolates. After eating a chocolate you leave only a wrapper.
    /// You begin with eating chocolate number 0. Then you omit the next M − 1 chocolates or wrappers on the circle, and eat the following one.
    /// More precisely, if you ate chocolate number X, then you will next eat the chocolate with number (X + M) modulo N (remainder of division).
    /// You stop eating when you encounter an empty wrapper.
    /// For example, given integers N = 10 and M = 4. You will eat the following chocolates: 0, 4, 8, 2, 6.
    /// The goal is to count the number of chocolates that you will eat, following the above rules.
    /// Write a function:
    /// class Solution { public int solution(int N, int M); }
    /// that, given two positive integers N and M, returns the number of chocolates that you will eat.
    /// For example, given integers N = 10 and M = 4. the function should return 5, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N and M are integers within the range [1..1,000,000,000]. </summary>
    /// <param name="N">The number of chocolates arranged in a circle</param>
    /// <param name="M">The step size for eating chocolates</param>
    /// <returns>The number of chocolates that will be eaten</returns>
    let ChocolatesByNumbers (N: int) (M: int) : int =
        let rec gcd a b =
            if b = 0 then a
            else gcd b (a % b)
        N / (gcd N M)

    /// <summary> A prime is a positive integer X that has exactly two distinct divisors: 1 and X. The first few prime integers are 2, 3, 5, 7, 11 and 13.
    /// A prime D is called a prime divisor of a positive integer P if there exists a positive integer K such that D * K = P. For example, 2 and 5 are prime divisors of 20.
    /// You are given two positive integers N and M. The goal is to check whether the sets of prime divisors of integers N and M are exactly the same.
    /// For example, given:
    /// N = 15 and M = 75, the prime divisors are the same: {3, 5};
    /// N = 10 and M = 30, the prime divisors aren't the same: {2, 5} is not equal to {2, 3, 5};
    /// N = 9 and M = 5, the prime divisors aren't the same: {3} is not equal to {5}.
    /// Write a function:
    /// class Solution { public int solution(int[] A, int[] B); }
    /// that, given two non-empty arrays A and B of Z integers, returns the number of positions K for which the prime divisors of A[K] and B[K] are exactly the same.
    /// For example, given:
    /// A[0] = 15   B[0] = 75
    /// A[1] = 10   B[1] = 30
    /// A[2] = 3    B[2] = 5
    /// the function should return 1, because only one pair (15, 75) has the same set of prime divisors.
    /// Write an efficient algorithm for the following assumptions:
    /// Z is an integer within the range [1..100,000];
    /// each element of arrays A and B is an integer within the range [1..2,147,483,647]. </summary>
    /// <param name="A">An array of integers</param>
    /// <param name="B">An array of integers</param>
    /// <returns>The number of positions K for which the prime divisors of A[K] and B[K] are exactly the same</returns>
    let CommonPrimeDivisors (A: int[]) (B: int[]) : int =
        let rec gcd a b =
            if b = 0 then a
            else gcd b (a % b)
        let rec removeCommonPrimeDivisors x y =
            let g = gcd x y
            if g = 1 then x
            else removeCommonPrimeDivisors (x / g) y
        let count = ref 0
        for i in 0 .. A.Length - 1 do
            let a = A.[i]
            let b = B.[i]
            let g = gcd a b
            if removeCommonPrimeDivisors a g = 1 && removeCommonPrimeDivisors b g = 1 then
                count := !count + 1
        !count