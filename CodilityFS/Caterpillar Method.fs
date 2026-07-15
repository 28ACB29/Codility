namespace CodilityFS

module Caterpillar_Method =

    /// <summary> A non-empty array A consisting of N numbers is given. The array is sorted in non-decreasing order. The absolute distinct count of this array is the number of distinct absolute values among the elements of the array. </summary>
    /// For example, consider array A such that:
    ///   A[0] = -5
    ///   A[1] = -3
    ///   A[2] = -1
    ///   A[3] =  0
    ///   A[4] =  3
    ///   A[5] =  6
    /// The absolute distinct count of this array is 5, because there are 5 distinct absolute values among the elements of this array, namely 0, 1, 3, 5 and 6.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given a non-empty array A consisting of N numbers, returns absolute distinct count of array A.
    /// For example, given array A such that:
    ///   A[0] = -5
    ///   A[1] = -3
    ///   A[2] = -1
    ///   A[3] =  0
    ///   A[4] =  3
    ///   A[5] =  6
    /// the function should return 5, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..100,000];
    /// each element of array A is an integer within the range [−2,147,483,648..2,147,483,647];
    /// array A is sorted in non-decreasing order. </summary>
    /// <param name="A">A non-empty array of integers sorted in non-decreasing order.</param>
    /// <returns>The absolute distinct count of the array A.</returns>
    let AbsDistinct (A: int array) : int =
        let N = A.Length
        let mutable left = 0
        let mutable right = N - 1
        let mutable count = 0
        while left <= right do
            let leftAbs = abs A[left]
            let rightAbs = abs A[right]
            if leftAbs > rightAbs then
                count <- count + 1
                while left <= right && abs A[left] = leftAbs do
                    left <- left + 1
            elif leftAbs < rightAbs then
                count <- count + 1
                while left <= right && abs A[right] = rightAbs do
                    right <- right - 1
            else // leftAbs = rightAbs
                count <- count + 1
                while left <= right && abs A[left] = leftAbs do
                    left <- left + 1
                while left <= right && abs A[right] = rightAbs do
                    right <- right - 1
        count

    /// <summary> An integer M and a non-empty array A consisting of N non-negative integers are given. All integers in array A are less than or equal to M.
    /// A pair of integers (P, Q), such that 0 ≤ P ≤ Q < N, is called a slice of array A. The slice consists of the elements A[P], A[P + 1], ..., A[Q]. A distinct slice is a slice consisting of only unique numbers. That is, no individual number occurs more than once in the slice.
    /// For example, consider integer M = 6 and array A such that:
    ///     A[0] = 3
    ///     A[1] = 4
    ///     A[2] = 5
    ///     A[3] = 5
    ///     A[4] = 2
    /// There are exactly nine distinct slices: (0, 0), (0, 1), (0, 2), (1, 1), (1, 2), (2, 2), (3, 3), (3, 4) and (4, 4).
    /// The goal is to calculate the number of distinct slices.
    /// Write a function:
    /// class Solution { public int solution(int M, int[] A); }
    /// that, given an integer M and a non-empty array A consisting of N integers, returns the number of distinct slices.
    /// If the number of distinct slices is greater than 1,000,000,000, the function should return 1,000,000,000.
    /// For example, given integer M = 6 and array A such that:
    ///     A[0] = 3
    ///     A[1] = 4
    ///     A[2] = 5
    ///     A[3] = 5
    ///     A[4] = 2
    /// the function should return 9, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..100,000];
    /// M is an integer within the range [0..100,000];
    /// each element of array A is an integer within the range [0..M]. </summary>
    /// <param name="M">An integer representing the maximum value of any element in the array.</param>
    /// <param name="A">A non-empty array of non-negative integers, each less than or equal to M.</param>
    /// <returns>The number of distinct slices in the array A, or 1,000,000,000 if the count exceeds this value.</returns>
    let CountDistinctSlices (M: int) (A: int array) : int =
        let N = A.Length
        let seen = Array.create (M + 1) false
        let mutable left = 0
        let mutable right = 0
        let mutable count = 0
        while left < N do
            while right < N && not seen[A[right]] do
                seen[A[right]] <- true
                count <- count + (right - left + 1)
                if count >= 1000000000 then
                    count <- 1000000000
                    left <- N // Exit the outer loop
                right <- right + 1
            seen[A[left]] <- false
            left <- left + 1
        count

    /// <summary> An array A consisting of N integers is given. A triplet (P, Q, R) is triangular if it is possible to build a triangle with sides of lengths A[P], A[Q] and A[R]. In other words, triplet (P, Q, R) is triangular if 0 ≤ P < Q < R < N and:
    /// A[P] + A[Q] > A[R],
    /// A[Q] + A[R] > A[P],
    /// A[R] + A[P] > A[Q].
    /// For example, consider array A such that:
    ///   A[0] = 10    A[1] = 2    A[2] = 5
    ///   A[3] = 1     A[4] = 8    A[5] = 12
    /// There are four triangular triplets that can be constructed from elements of this array, namely (0, 2, 4), (0, 2, 5), (0, 4, 5), and (2, 4, 5).
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given an array A consisting of N integers, returns the number of triangular triplets in this array.
    /// For example, given array A such that:
    ///   A[0] = 10    A[1] = 2    A[2] = 5
    ///   A[3] = 1     A[4] = 8    A[5] = 12
    /// the function should return 4, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [0..1,000];
    /// each element of array A is an integer within the range [1..1,000,000,000]. </summary>
    /// <param name="A">An array of integers.</param>
    /// <returns>The number of triangular triplets in the array A.</returns>
    let CountTriangles (A: int array) : int =
        let N = A.Length
        if N < 3 then 0
        else
            let sortedA = Array.sort A
            let mutable count = 0
            for i in 0 .. N - 3 do
                let mutable k = i + 2
                for j in i + 1 .. N - 2 do
                    while k < N && sortedA[i] + sortedA[j] > sortedA[k] do
                        k <- k + 1
                    count <- count + (k - j - 1)
            count

    /// <summary> Let A be a non-empty array consisting of N integers.
    /// The abs sum of two for a pair of indices (P, Q) is the absolute value |A[P] + A[Q]|, for 0 ≤ P ≤ Q < N.
    /// For example, the following array A:
    ///   A[0] =  1
    ///   A[1] =  4
    ///   A[2] = -3
    /// has pairs of indices (0, 0), (0, 1), (0, 2), (1, 1), (1, 2), (2, 2).
    /// The abs sum of two for the pair (0, 0) is A[0] + A[0] = |1 + 1| = 2.
    /// The abs sum of two for the pair (0, 1) is A[0] + A[1] = |1 + 4| = 5.
    /// The abs sum of two for the pair (0, 2) is A[0] + A[2] = |1 + (−3)| = 2.
    /// The abs sum of two for the pair (1, 1) is A[1] + A[1] = |4 + 4| = 8.
    /// The abs sum of two for the pair (1, 2) is A[1] + A[2] = |4 + (−3)| = 1.
    /// The abs sum of two for the pair (2, 2) is A[2] + A[2] = |(−3) + (−3)| = 6.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given a non-empty array A consisting of N integers, returns the minimal abs sum of two for any pair of indices in this array.
    /// For example, given the following array A:
    ///   A[0] =  1
    ///   A[1] =  4
    ///   A[2] = -3
    /// the function should return 1, as explained above.
    /// Given array A:
    ///   A[0] = -8
    ///   A[1] =  4
    ///   A[2] =  5
    ///   A[3] =-10
    ///   A[4] =  3
    /// the function should return |(−8) + 5| = 3.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..100,000];
    /// each element of array A is an integer within the range [−1,000,000,000..1,000,000,000]. </summary>
    /// <param name="A">A non-empty array of integers.</param>
    /// <returns>The minimal abs sum of two for any pair of indices in the array A.</returns>
    let MinAbsSumOfTwo (A: int array) : int =
        let N = A.Length
        let sortedA = Array.sort A
        let mutable left = 0
        let mutable right = N - 1
        let mutable minAbsSum = System.Int32.MaxValue
        while left <= right do
            let absSum = abs (sortedA[left] + sortedA[right])
            if absSum < minAbsSum then
                minAbsSum <- absSum
            if abs (sortedA[left]) > abs (sortedA[right]) then
                left <- left + 1
            else
                right <- right - 1
        minAbsSum