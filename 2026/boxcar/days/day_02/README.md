<article class="day-desc"><h2>--- Day 2: Fulminating Farmland ---</h2><p>You ride the train to its first stop: a large farm surrounded by fields. The Elves explain that you're not actually here for anything the farm grows; apparently, this farm also collects <em>thunder</em> from passing storms. This explains the surprisingly rumbly crates being loaded onto the train.</p>
<p>In an attempt to distance yourself from the noise, you take a walk and explore some of the farm. After a few minutes, you come across some Elves tinkering with an interesting-looking <em>robot</em>.</p>
<p>From a brief conversation, you learn that the robot's job is to follow a long series of colorful <em>waypoints</em>, automatically watering, fertilizing, and weeding as it travels. The Elves are trying to figure out <em>how far</em> the robot's current program will take it.</p>
<p>The waypoints appear in a repeating pattern of six colors: <em>red</em> (<code>r</code>), <em>orange</em> (<code>o</code>), <em>yellow</em> (<code>y</code>), <em>green</em> (<code>g</code>), <em>blue</em> (<code>b</code>), and <em>violet</em> (<code>v</code>). The robot starts at a <em>red</em> waypoint. So, the first few waypoints look like this:</p>
<pre><code>roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv...</code></pre>
<p>The robot has a <em>program</em> (your puzzle input) which tells it which color of waypoint to go to next. The robot always goes to the very next waypoint of the indicated color. So, if the robot were at a <em>red</em> waypoint, an instruction of <code>o</code> would cause it to travel a distance of <code>1</code> (to the waypoint directly in front of it), while an instruction of <code>r</code> would cause it to travel a distance of <code>6</code> before it found the next <em>red</em> waypoint.</p>
<p>For example, using <code>^</code> to mark the robot's current position, suppose the robot had a program of <code>obbvb</code>:</p>
<pre><code>roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
^ initial robot position

roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
 ^ robot travels distance 1 to next orange waypoint

roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
    ^ robot travels distance 3 to next blue waypoint

roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
          ^ robot travels distance 6 to next blue waypoint

roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
           ^ robot travels distance 1 to next violet waypoint

roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv
                ^ robot travels distance 5 to next blue waypoint
</code></pre>
<p>After these instructions, the robot has traveled a total distance of <code><em>16</em></code>.</p>
<p>Here are a few more examples:</p>
<ul>
<li>A robot with program <code>roygbv</code> would travel a total distance of <code><em>11</em></code>.</li>
<li>A robot with program <code>vbgyor</code> would travel a total distance of <code><em>30</em></code>.</li>
<li>A robot with program <span title="For some reason, this turns out to be a very bouncy robot."><code>vvvvvv</code></span> would travel a total distance of <code><em>35</em></code>.</li>
</ul>
<p>However, the robot's actual program is much longer. <em>Starting at a red waypoint, what distance would the program cause the robot to travel?</em></p>
</article>
