import java.io.File

fun getIdFreqs(filename: String) =
    File(filename)
        .readLines()
        .map { Integer.parseInt(it) }
        .groupingBy { it }
        .eachCount()
        .toList()
        .sortedBy { it.second }

fun solve(idFreqs: List<Pair<Int, Int>>) =
    idFreqs
        .map { it.first }
        .reduce { acc, e -> acc * e }

val idFreqs = getIdFreqs(args[0])
println(solve(idFreqs.takeLast(3)))
println(solve(idFreqs.take(3)))
