import java.io.File
import java.util.PriorityQueue
import java.util.TreeMap
import kotlin.comparisons.compareBy

typealias Node = Pair<Int, Int>
typealias Node2Distance = Map<Node, Int>
typealias Graph = Map<Node, Pair<Char, Set<Node>>>
typealias FatNode = Set<Node>

fun readGraphs(filename: String): List<Graph> =
    File(filename).readText().trim().split("\n\n").map { str ->
        val cells = str.trim().split("\n")
            .flatMapIndexed { r, line ->
                line.mapIndexed { c, e ->
                    Triple(r, c, e)
                }
            }
            .filter { [_, _, v] -> v != '#' }
        cells.map { (val r = first, val c = second, val e = third) ->
            Pair(Pair(r, c), Pair(e, cells.filter { [or, oc, _] ->
                (oc == c && (or == r - 1 || or == r + 1)) ||
                        (or == r && (oc == c - 1 || oc == c + 1))
            }.map { Pair(it.first, it.second) }.toSet()))
        }.toMap()
    }.toList()

fun bfs(graph: Graph, currs: Collection<Node>, distances: Map<Node, Int>, dist: Int): Map<Node, Int> {
    val succs = currs.flatMap { graph[it]!!.second }.filterNot { it in distances }
    return if (succs.isEmpty()) distances
    else
        bfs(graph, succs, succs.fold(distances) { acc, n ->
            if (dist < distances.getOrDefault(n, graph.count()))
                acc + Pair(n, dist)
            else acc
        }, dist + 1)
}

fun solver1(graph: Graph): Long {
    val starts = graph.filter { it.value.first == 'S' }.keys
    return bfs(graph, starts, starts.associateWith { 0 }, 1)
        .filter { [k, _] -> graph[k]!!.first == '@' }
        .values
        .sum()
        .toLong()
}

class CustomPriorityQueue<K, P> (cmp: Comparator<P>) {
    val container = TreeMap<P, MutableSet<K>>(cmp)
    val revContainer = HashMap<K, P>()

    fun offer(o: K, priority: P) {
        revContainer.remove(o)?.let { oldPriority ->
            val t = container[oldPriority]!!
            if (t.remove(o) && t.isEmpty())
                container.remove(oldPriority)
        }
        container.getOrPut(priority) { mutableSetOf() }.add(o)
        revContainer[o] = priority
    }

    fun poll(): K {
        [val p, val elements] = container.firstEntry()
        return elements.first().also {
            elements.remove(it)
            if (elements.isEmpty()) container.remove(p)
            revContainer.remove(it)
        }
    }
}

fun solver2(graph: Graph): Int {
    fun neighborsOf(node: FatNode) =
        listOf(Pair(-1, 0), Pair(1, 0), Pair(0, 1), Pair(0, -1)).map { [rd, cd] ->
            node.map { old ->
                val new = Pair(old.first + rd, old.second + cd)
                if (new in graph) new else old
            }.toSet()
        }.distinct()

    val shelters = graph.filter { it.value.first == 'S' }.keys
    val cell2Distance = bfs(graph, shelters, shelters.associateWith { 0 }, 1)
    val maxx = graph.count()
    val h = { c: FatNode -> c.maxOf{ cell2Distance.getValue(it) } }
    val start = graph.filter { it.value.first == '@' }.keys
    val g = mutableMapOf(start to 0).withDefault { maxx }
    val open = CustomPriorityQueue<FatNode, Pair<Int, Int>>(compareBy ({ it.first }, {it.second}))
    var curr: FatNode

    open.offer(start, Pair(h(start), h(start)))
    do {
        curr = open.poll()
        val gOfCurr = g[curr]!!
        val newGOfS = gOfCurr + 1
        neighborsOf(curr).filter { newGOfS < g.getValue(it) && it != curr }
            .forEach { s ->
                val newFOfS = newGOfS + h(s)
                open.offer(s, Pair(newFOfS, h(s)))
                g[s] = newGOfS
            }
    } while (curr != shelters)

    return g.getValue(curr)
}

val graphs = readGraphs(args[0])
println(graphs.map(::solver1).reduce { a, b -> a * b })
println(graphs.map(::solver2).reduce { a, b -> a * b })
