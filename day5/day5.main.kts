import java.io.File

fun readInstructions(filename: String): List<(Int) -> Int> =
    File(filename).readText().trim().split(" ").map {
        val s = it.substring(1, it.length - 1).trim()
        when (s[0]) {
            'b' -> { x -> (x / 10) }
            'o' -> { x -> Integer.toOctalString(x).toInt() }
            '*' -> { x -> (x * s.substring(1).toInt()) }
            '/' -> { x -> (x / s.substring(1).toInt()) }
            else -> if (s.indexOf("->") > 0) {
                [val a, val b] = s.split("->");
                { x -> x.toString().replace(a, b).toInt() }
            } else {
                val tmp = Integer.parseInt(s);
                { x -> x * 10 + tmp }
            }
        }
    }

fun solve(instructions: List<(Int) -> Int>, presses: Int, isInLimit: (Int) -> Boolean): Int {
    fun helper(seen: Set<Int>, worklist: List<Int>, n: Int): Int =
        if (n == 0 || worklist.isEmpty()) {
            seen.sum()
        } else {
            val nextNums = worklist.flatMap { v -> instructions.map { it(v) } }
                .filter(isInLimit)
                .filterNot(seen::contains)
            helper(seen.union(nextNums), nextNums, n - 1)
        }
    return helper(setOf(0), listOf(0), presses)
}


val instructions = readInstructions(args[0])
println(solve(instructions, 3) { true })
println(solve(instructions, -1) { it <= 9999 })
