# The original's rules

How Commandos: Behind Enemy Lines behaves, as read from its program, and
what the engine is written from. Words and numbers alone: no code of the
original's, nor anything made from it, belongs here or in the engine.

Distances are in the ground's units, in which a man is 20 across. *Not known*
marks what has not been read yet; the engine's own number for it, if it has
one, says so where it stands.

## Time

- The game moves in ticks, one to a frame, at 20 a second and no faster.
  A slower computer plays it slower.
- A script's speeds are distances in a tick, and its waits are in ticks.

## Walking

- A soldier and a commando walk at 2.5.
- The Green Beret and the Driver run at 6, the others at 5. One who carries
  something heavy runs at 1 less.
- One crawls as fast as one walks, and never runs lying down.
- A route that gives no speed is walked at 1.5. One that gives no type is
  walked round and round.
- A patrol marches in columns, two where its script does not say, though all
  but one of the missions' patrols say one. The places in it are 40 and 30
  apart. Which of the two is along the march is not known.

## Seeing

- An eye that its script says nothing of sees 800 far, and 35 degrees to each
  side of where it faces. A script's `MOD` is half how far, and its `ANG` the
  whole angle.
- One who lies down is seen from half as far.
- One is within the angle as soon as any of him is, being 10 to each side.
- A look goes in a straight line from the top of the head of who looks to the
  top of the other's. A soldier is 29 tall, and a commando too once he has
  lain down for the first time; until then he is 40. Lying down he is an
  eighth of 29.
- Ground that rises above that line stops the look: at each edge between two
  of the mission's sectors, the higher of them counts. A sector with flag 16,
  which is a rock or a cliff the mission gives no height, stops every look.
- The bodies of things, as a lorry, stop it too. How, the engine does not
  know yet.
- A guard turns his head from side to side as a sine does, 50 degrees to each
  side in 100 ticks, unless his script's `ANGBARRIDO` and `DEMORA` say
  otherwise. Guards begin at different moments, by their names.
- Once he watches someone, his eyes stay on him. When he has not seen him for
  four looks running, he has lost him, and looks about again.
- While he watches he sometimes sees further and narrower, up to twice as far.
  When, is not known well enough to be in the engine.

## How far it is checked

The missions' own starts are a test of the rules on seeing, since a mission
hardly begins with its men in sight. Of the 70 men of 18 missions, left
standing where they begin while the guards walk, 57 are seen by nobody in the
first minute. Put on the ground at random within 400 of there, three in four
are seen. The 13 are in missions 2, 4, 6, 13 and 15, and why is not known: a
prisoner is among them, and patrols that should still be indoors may be.

## Not known

What a soldier does about what he sees, how soon he shoots, what he hears, and
how an alarm spreads.
