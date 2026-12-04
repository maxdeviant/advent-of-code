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
