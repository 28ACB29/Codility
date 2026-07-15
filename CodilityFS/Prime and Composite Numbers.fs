namespace CodilityFS

module Prime_and_Composite_Numbers =

    /// <summary> A positive integer D is a factor of a positive integer N if there exists an integer M such that N = D * M.
    /// For example, 6 is a factor of 24, because M = 4 satisfies the above condition (24 = 6 * 4).
    /// Write a function:
    /// class Solution { public int solution(int N); }
    /// that, given a positive integer N, returns the number of its factors.
    /// For example, given N = 24, the function should return 8, because 24 has 8 factors, namely 1, 2, 3, 4, 6, 8, 12, 24. There are no other factors of 24.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..2,147,483,647]. </summary>
    /// <param name="N">A positive integer</param>
    /// <returns>The number of factors of N</returns>
    let CountFactors (N: int) : int =
        let mutable count = 0
        let sqrtN = int (sqrt (float N))
        for i in 1 .. sqrtN do
            if N % i = 0 then
                count <- count + 2 // i and N/i are both factors
        if sqrtN * sqrtN = N then
            count <- count - 1 // Correct for a perfect square
        count

    /// <summary> An integer N is given, representing the area of some rectangle.
    /// The area of a rectangle whose sides are of length A and B is A * B, and the perimeter is 2 * (A + B).
    /// The goal is to find the minimal perimeter of any rectangle whose area equals N. The sides of this rectangle should be only integers.
    /// For example, given integer N = 30, rectangles of area 30 are:
    /// (1, 30), with a perimeter of 62,
    /// (2, 15), with a perimeter of 34,
    /// (3, 10), with a perimeter of 26,
    /// (5, 6), with a perimeter of 22.
    /// Write a function:
    /// class Solution { public int solution(int N); }
    /// that, given an integer N, returns the minimal perimeter of any rectangle whose area is exactly equal to N.
    /// For example, given an integer N = 30, the function should return 22, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..1,000,000,000]. </summary>
    /// <param name="N">An integer representing the area of a rectangle</param>
    /// <returns>The minimal perimeter of any rectangle whose area equals N</returns>
    let MinPerimeterRectangle (N: int) : int =
        let mutable minPerimeter = System.Int32.MaxValue
        let sqrtN = int (sqrt (float N))
        for i in 1 .. sqrtN do
            if N % i = 0 then
                let j = N / i
                let perimeter = 2 * (i + j)
                if perimeter < minPerimeter then
                    minPerimeter <- perimeter
        minPerimeter

    /// <summary> A non-empty array A consisting of N integers is given.
    /// A peak is an array element which is larger than its neighbours. More precisely, it is an index P such that 0 < P < N − 1 and A[P − 1] < A[P] > A[P + 1].
    /// For example, the following array A:
    ///     A[0] = 1
    ///     A[1] = 5
    ///     A[2] = 3
    ///     A[3] = 4
    ///     A[4] = 3
    ///     A[5] = 4
    ///     A[6] = 1
    ///     A[7] = 2
    ///     A[8] = 3
    ///     A[9] = 4
    ///     A[10] = 6
    ///     A[11] = 2
    /// has exactly four peaks: elements 1, 3, 5 and 10.
    /// You are going on a trip to a range of mountains whose relative heights are represented by array A, as shown in a figure below. You have to choose how many flags you should take with you. The goal is to set the maximum number of flags on the peaks, according to certain rules.
    /// Flags can only be set on peaks. What's more, if you take K flags, then the distance between any two flags should be greater than or equal to K. The distance between indices P and Q is the absolute value |P − Q|.
    /// For example, given the mountain range represented by array A, above, with N = 12, if you take:
    /// two flags, you can set them on peaks 1 and 5;
    /// three flags, you can set them on peaks 1, 5 and 10;
    /// four flags, you can set only three flags, on peaks 1, 5 and 10.
    /// You can therefore set a maximum of three flags in this case.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given a non-empty array A of N integers, returns the maximum number of flags that can be set on the peaks of the array.
    /// For example, the following array A:
    ///     A[0] = 1
    ///     A[1] = 5
    ///     A[2] = 3
    ///     A[3] = 4
    ///     A[4] = 3
    ///     A[5] = 4
    ///     A[6] = 1
    ///     A[7] = 2
    ///     A[8] = 3
    ///     A[9] = 4
    ///     A[10] = 6
    ///     A[11] = 2
    /// has exactly four peaks: elements 1, 3, 5 and 10.
    /// The function should return 3, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..400,000];
    /// each element of array A is an integer within the range [0..1,000,000,000]. </summary>
    /// <param name="A">An array of integers representing the relative heights of a range of mountains</param>
    /// <returns>The maximum number of flags that can be set on the peaks of the array</returns>
    let MaxFlags (A: int[]) : int =
        let n = A.Length
        let mutable peaks = []
        for i in 1 .. n - 2 do
            if A.[i] > A.[i - 1] && A.[i] > A.[i + 1] then
                peaks <- i :: peaks
        peaks <- List.rev peaks
        let peakCount = List.length peaks
        if peakCount = 0 then
            0
        else
            let mutable maxFlags = 1
            for k in 2 .. peakCount do
                let mutable flagsUsed = 1
                let mutable lastFlag = List.head peaks
                for p in List.tail peaks do
                    if p - lastFlag >= k then
                        flagsUsed <- flagsUsed + 1
                        lastFlag <- p
                    if flagsUsed = k then
                        break
                maxFlags <- max maxFlags flagsUsed
            maxFlags

    /// <summary> A non-empty array A consisting of N integers is given.
    /// A peak is an array element which is larger than its neighbors. More precisely, it is an index P such that 0 < P < N − 1,  A[P − 1] < A[P] and A[P] > A[P + 1].
    /// For example, the following array A:
    ///     A[0] = 1
    ///     A[1] = 2
    ///     A[2] = 3
    ///     A[3] = 4
    ///     A[4] = 3
    ///     A[5] = 4
    ///     A[6] = 1
    ///     A[7] = 2
    ///     A[8] = 3
    ///     A[9] = 4
    ///     A[10] = 6
    ///     A[11] = 2
    /// has exactly three peaks: 3, 5, 10.
    /// We want to divide this array into blocks containing the same number of elements. More precisely, we want to choose a number K that will yield the following blocks:
    ///     A[0], A[1], ..., A[K − 1],
    ///     A[K], A[K + 1], ..., A[2K − 1],
    ///     ...
    ///     A[N − K], A[N − K + 1], ..., A[N − 1].
    /// What's more, every block should contain at least one peak. Notice that extreme elements of the blocks (for example A[K − 1] or A[K]) can also be peaks, but only if they have both neighbors (including one in an adjacent blocks).
    /// The goal is to find the maximum number of blocks into which the array A can be divided.
    /// Array A can be divided into blocks as follows:
    /// one block (1, 2, 3, 4, 3, 4, 1, 2, 3, 4, 6, 2). This block contains three peaks.
    /// two blocks (1, 2, 3, 4, 3, 4) and (1, 2, 3, 4, 6, 2). Every block has a peak.
    /// three blocks (1, 2, 3, 4), (3, 4, 1, 2), (3, 4, 6, 2). Every block has a peak. Notice in particular that the first block (1, 2, 3, 4) has a peak at A[3], because A[2] < A[3] > A[4], even though A[4] is in the adjacent block.
    /// However, array A cannot be divided into four blocks, (1, 2, 3), (4, 3, 4), (1, 2, 3) and (4, 6, 2), because the (1, 2, 3) blocks do not contain a peak. Notice in particular that the (4, 3, 4) block contains two peaks: A[3] and A[5].
    /// The maximum number of blocks that array A can be divided into is three.
    /// Write a function:
    /// class Solution { public int solution(int[] A); }
    /// that, given a non-empty array A consisting of N integers, returns the maximum number of blocks into which A can be divided.
    /// If A cannot be divided into some number of blocks, the function should return 0.
    /// For example, given:
    ///     A[0] = 1
    ///     A[1] = 2
    ///     A[2] = 3
    ///     A[3] = 4
    ///     A[4] = 3
    ///     A[5] = 4
    ///     A[6] = 1
    ///     A[7] = 2
    ///     A[8] = 3
    ///     A[9] = 4
    ///     A[10] = 6
    ///     A[11] = 2
    /// the function should return 3, as explained above.
    /// Write an efficient algorithm for the following assumptions:
    /// N is an integer within the range [1..100,000];
    /// each element of array A is an integer within the range [0..1,000,000,000]. </summary>
    /// <param name="A">An array of integers representing the relative heights of a range of mountains</param>
    /// <returns>The maximum number of blocks into which the array A can be divided</returns>
    let Peaks (A: int[]) : int =
        let n = A.Length
        let mutable peaks = []
        for i in 1 .. n - 2 do
            if A.[i] > A.[i - 1] && A.[i] > A.[i + 1] then
                peaks <- i :: peaks
        peaks <- List.rev peaks
        let peakCount = List.length peaks
        if peakCount = 0 then
            0
        else
            let mutable maxBlocks = 1
            for k in 2 .. peakCount do
                if n % k = 0 then
                    let blockSize = n / k
                    let mutable blockHasPeak = Array.create k false
                    for p in peaks do
                        let blockIndex = p / blockSize
                        blockHasPeak.[blockIndex] <- true
                    if Array.forall id blockHasPeak then
                        maxBlocks <- max maxBlocks k
            maxBlocks