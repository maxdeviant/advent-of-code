<article class="day-desc"><h2>--- Day 3: Foggy Forest ---</h2><p>The train comes to a stop in a large, misty forest. The Elves are here for <em>petrichor</em>, and they need the highest quality petrichor possible. The best petrichor comes from natural forests, but the Elves are having trouble remembering whether this part of the forest is <a href="https://en.wikipedia.org/wiki/Old-growth_forest" target="_blank">natural</a> or <a href="https://en.wikipedia.org/wiki/Tree_plantation" target="_blank">artificial</a>.</p>
<p>The local <a href="https://en.wikipedia.org/wiki/Afforestation" target="_blank">afforestation</a> protocols call for trees in artificial forests to be somewhat evenly spaced, causing them to sometimes appear in predictable arrangements. Even if the forest has been left unattended for a while, these predictable arrangements can sometimes still be detected.</p>
<p>That's where you come in. The Elves hand you a map of all of the trees in the area (your puzzle input).</p>
<p>The map is a grid where each position either contains a tree (<code>#</code>) or just ground (<code>.</code>). Your job is to count the number of times that four trees occur exactly at the four corners of a grid-aligned <a href="https://en.wikipedia.org/wiki/Square" target="_blank">square</a>.</p>
<p>For example, each of these small maps contains one square:</p>
<pre><code>#...#
.....
.....
.....
#...#
</code></pre>
<pre><code>.#..#
.....
.....
.#..#
.....
</code></pre>
<pre><code>.....
.....
.##..
.##..
.....
</code></pre>
<pre><code>#.###
.<em>#</em>#.<em>#</em>
##.##
.#.#.
.<em>#</em>#.<em>#</em>
</code></pre>
<p>These maps each contain two squares:</p>
<pre><code>#..#
.##.
.##.
#..#
</code></pre>
<pre><code>#...#
.....
..#.#
.....
#.#.#
</code></pre>
<pre><code>#...#..
.......
..#...#
.......
#...#..
.......
..#...#
</code></pre>
<pre><code>.##..
.##.#
.....
#.##.
..##.
</code></pre>
<p>This map contains <code><em>5</em></code> squares (four small and one large):</p>
<pre><code>#.#.#
.....
#.#.#
.....
#.#.#
</code></pre>
<p>This map contains <code><em>30</em></code> squares:</p>
<pre><code>#####
#####
#####
#####
#####
</code></pre>
<p>Analyze your map of all the trees in the area. <em>How many squares does the map contain?</em></p>
</article>
<article class="day-desc"><h2 id="part2">--- Part Two ---</h2><p>As you're finishing your analysis, one of the Elves points out that the local afforestation protocols don't actually require that the trees be planted in a grid-aligned way. The resulting squares might be <em>rotated</em>!</p>
<p>Your job is once again to count squares, but now, you'll need to include squares at any rotation. For example, these maps each contain one square:</p>
<pre><code>#...#
.....
.....
.....
#...#
</code></pre>
<pre><code>.#...
....#
.....
#....
...#.
</code></pre>
<pre><code>..#..
.....
#...#
.....
..#..
</code></pre>
<pre><code>....#..
.......
#......
.......
......#
.......
..#....
</code></pre>
<p>These maps each contain <code><em>6</em></code> squares (four small squares, a <span title="What do you call a psychic Dwarf who has escaped from prison? A small medium at large!">medium</span> square, and a large square):</p>
<pre><code>#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
</code></pre>
<pre><code>..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
</code></pre>
<p>This map contains <code><em>5</em></code> squares:</p>
<pre><code>#.###
.##.#
##.##
.#.#.
.##.#
</code></pre>
<p>This map contains <code><em>196</em></code> squares:</p>
<pre><code>#######
#######
#######
#######
#######
#######
#######
</code></pre>
<p>Analyze your map again. Allowing for rotated squares, <em>how many squares does the map contain?</em></p>
</article>
