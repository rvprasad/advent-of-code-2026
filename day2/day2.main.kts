import java.io.File

fun readProgram(filename: String) = File(filename).readText().trim()

fun rotate(
    l: List<Char>,
    i: Int,
) = l.subList(i, l.size) + l.subList(0, i)

fun solve1(program: String): Int {
    val insts = "oygbvr".toList()
    val dists = (1..7).toList()
    val currAndInst2Dist =
        insts
            .zip(dists)
            .flatMap { (i, d) ->
                List(6) { i }.zip(rotate(insts, d)).zip(dists)
            }.toMap()
    return program
        .fold(Pair(0, 'r')) { (d, c), i ->
            Pair(d + currAndInst2Dist.getValue(Pair(c, i)), i)
        }.first
}

fun solve2(program: String): Int {
    val inst2Freq = program.groupingBy { it }.eachCount()
    return "rvbgyo"
        .flatMap { i -> List(inst2Freq.getOrDefault(i, 0)) { i } }
        .joinToString("")
        .let { solve1(it) }
}

val program = readProgram(args[0])
println(solve1(program))
println(solve2(program))
