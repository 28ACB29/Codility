namespace CodilityFS

module Leader =

    /// <summary> An array A consisting of N integers is given. The dominator of array A is the value that occurs in more than half of the elements of A.
    /// For example, consider array A such that
    ///  A[0] = 3    A[1] = 4    A[2] =  3
    ///  A[3] = 2    A[4] = 3    A[5] = -1
    ///  A[6] = 3    A[7] = 3
    /// The dominator of A is 3 because it occurs in 5 out of 8 elements of A (namely in those with indices 0, 2, 4, 6 and 7) and 5 is more than a half of 8.
    /// Write a function
    /// class Solution { public int solution(int[] A); }
    /// that, given an array A consisting of N integers, returns index of any element of array A in which the dominator of A occurs. The function should return −1 if array A does not have a dominator.
    /// For example, given array A such that
    ///  A[0] = 3    A[1] = 4    A[2] =  3
    ///  A[3] = 2    A[4] = 3    A[5] = -1
    ///  A[6] = 3    A[7] = 3
    /// The function may return 0, 2, 4, 6 or 7, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [0..100,000];
    /// each element of array A is an integer within the range [−2,147,483,648..2,147,483,647]. </summary>
    /// <param name="A">An array of integers</param>
    /// <returns>Index of any element of array A in which the dominator of A occurs, or -1 if array A does not have a dominator</returns>
    let Dominator (A: int[]) : int =
        let n = A.Length
        let mutable size = 0
        let mutable value = 0
        for i in 0 .. n - 1 do
            if size = 0 then
                size <- 1
                value <- A.[i]
            else
                if A.[i] = value then
                    size <- size + 1
                else
                    size <- size - 1
        if size > 0 then
            let candidate = value
            let count = A |> Array.filter (fun x -> x = candidate) |> Array.length
            if count > n / 2 then
                A |> Array.findIndex (fun x -> x = candidate)
            else
                -1
        else
            -1

    /// <summary> A non-empty array A consisting of N integers is given.
    /// The leader of this array is the value that occurs in more than half of the elements of A.
    /// An equi leader is an index S such that 0 ≤ S < N − 1 and two sequences A[0], A[1], ..., A[S] and A[S + 1], A[S + 2], ..., A[N − 1] have leaders of the same value.
    /// For example, given array A such that:
    ///
    ///     A[0] = 4
    ///     A[1] = 3
    ///     A[2] = 4
    ///     A[3] = 4
    ///     A[4] = 4
    ///     A[5] = 2
    /// we can find two equi leaders:
    /// 0, because sequences: (4) and (3, 4, 4, 4, 2) have the same leader, whose value is 4.
    /// 2, because sequences: (4, 3, 4) and (4, 4, 2) have the same leader, whose value is 4.
    /// The goal is to count the number of equi leaders.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given a non-empty array A consisting of N integers, returns the number of equi leaders.
    /// For example, given:
    ///     A[0] = 4
    ///     A[1] = 3
    ///     A[2] = 4
    ///     A[3] = 4
    ///     A[4] = 4
    ///     A[5] = 2
    /// The function should return 2, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..100,000];
    /// each element of array A is an integer within the range [−1,000,000,000..1,000,000,000]. </summary>
    /// <param name="A">A non-empty array of integers</param>
    /// <returns>The number of equi leaders in the array</returns>
    let EquiLeader (A: int[]) : int =
        let n = A.Length
        let mutable size = 0
        let mutable value = 0
        for i in 0 .. n - 1 do
            if size = 0 then
                size <- 1
                value <- A.[i]
            else
                if A.[i] = value then
                    size <- size + 1
                else
                    size <- size - 1
        if size > 0 then
            let candidate = value
            let count = A |> Array.filter (fun x -> x = candidate) |> Array.length
            if count <= n / 2 then
                0
            else
                let leader = candidate
                let mutable equiLeaders = 0
                let mutable leftCount = 0
                for i in 0 .. n - 1 do
                    if A.[i] = leader then
                        leftCount <- leftCount + 1
                    let rightCount = count - leftCount
                    if leftCount > (i + 1) / 2 && rightCount > (n - i - 1) / 2 then
                        equiLeaders <- equiLeaders + 1
                equiLeaders
        else
            0