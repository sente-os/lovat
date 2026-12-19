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

## A lone soldier

- What he sees makes him nervous. Each tick takes 1 off, and each tick he sees
  a commando adds twice the square of how far that commando moved in it: 12
  for one who walks or crawls, 50 or 72 for one who runs, nothing for one who
  stands still.
- At 50, or his script's `UmbralNerviosismo`, he shoots. He is at 20 times that
  at once when the commando is nearer than 50, is in a boat, or has been fired
  on by another, and when he is hit himself.
- Once he has found a body he grows nervous of one who stands still too, by a
  twenty-fifth of his threshold a tick.
- On seeing someone he stops, shouts, turns to him in 5 ticks, draws and aims,
  and comes no closer. Below his threshold he only aims.
- A rifle or pistol hits whoever he sees: 30, and 15 to 20 ticks between shots.
- A machine gun fires in bursts across 20 degrees, a bullet in every second
  tick, each up to 5 off either way: 30 for whoever is within 5 of it.
- He has 100 of health.
- `BAP1` and `BANPE1` never leave their place: they turn and look for 100
  ticks. `BAP2` and `BANPE2` run there at 3, look to four sides for 30 ticks
  each, and walk back at 1.5.
- An enemy draws him before a sound does, and a sound before a body.
- He heeds only the first body he ever sees. After it he shouts the alarm, once.
  The alarm is nothing but a sound.

## A patrol

- It shouts, comes up to within 150 and aims. It shoots after 100 sightings of
  a commando on the move, or at once when one of its men is hit, or when its
  script says `NONSTOP`.
- It takes prisoners where there is a jail. In the first mission there is none,
  and it shoots.

## A machine-gun nest

- Its gunner shoots at whoever he sees, moving or not.
- He settles for 20 ticks first. The gun fires 10 bullets, one a tick, all at
  one spot, and rests for 10.
- That spot is where the target will be in 7 ticks, going on as he does.
- `ARCO`, in its script, is read and never used.
- How fast the gun turns is not known, nor how near one must be for the gunner
  to use his own weapon.

## Hearing

A sound has a radius and nothing else. Inside it, it is heard at any distance
and through any wall. After one, a soldier is deaf for 15 ticks.

| Sound | Heard to |
|---|---|
| an explosion | 1200 |
| a pistol | 600 |
| a nest | 500 |
| a rifle, a machine gun | 400 |
| the alarm, the decoy | 300 |
| "Body found", "Who goes there" | 150 |
| "Halt", "Attack" | 80 |
| a knife, a harpoon, steps | never |

## The player's men

| Man | Health |
|---|---|
| the Green Beret | 200 |
| the Marine, the Spy | 160 |
| the Driver, the Sapper | 130 |

| Weapon | Reaches | Takes | Ticks between shots |
|---|---|---|---|
| pistol | 300 | 40 | 1 |
| submachine gun | 400 | 100 a bullet, five of them across 20 degrees | 10 |
| harpoon | 200 | all | 60 |
| knife | by touch | all | the blow lands in the 6th tick |

- A shot needs a clear line from head to head, and then never misses.
- Who is sent to stab or lift follows his man, and plans his way again as that
  one moves. From which side he comes makes no difference.
- The Green Beret alone lifts bodies and barrels. Carrying one he never runs,
  and he drops it when hit.
- What is put down goes ahead of him, or to a side in steps of 11.25 degrees,
  where there is room.
- The first-aid kit gives 34, by touch, six times.

## Hiding and luring

- The decoy is put down beside him, and turned on and off from anywhere. While
  on, it is heard in every tick. Who comes to it stares at it for 400 ticks.
  A patrol shoots it the third time; the engine doesn't have that yet.
- The Green Beret buries himself on ground of kind 2 alone, in 60 ticks. The
  Marine dives where all of him is over water, in 40. Then neither is seen.
- One who is seen at it is not hidden. That is the manual's word; that he is
  hidden as soon as nobody sees him is the engine's guess.
- How fast the Marine dives is not known. The engine has him at 2.5.

## Climbing

- The Green Beret alone climbs, at an edge of a sector with flag 64.
- Up, he does 2 a tick until his head is 15 over the edge, then 4, then 5 ticks
  over it. Down, he backs over it, then does 4 for the first 15, then 3.

## The dinghy

- The Marine alone rows, from the first place, straight at where he is sent: it
  finds no way round. It goes at 4, and turns at 9.5 degrees a tick at most.
- One gets out only while it lies still, on ground within 35 of its height: at
  his own place's side first, then all round.
- A soldier who sees one in it shoots at once.

## What explodes

- A barrel blows up in the tick after anything but a blade or a harpoon harms
  it. Its blast takes 20000 from all that it touches within 100, the player's
  men among them.
- A blast goes in a straight line from 40 over the ground to the top of the
  target's nearest side. Higher ground stops it, and flag 16 does not.
- The station blows up of one blast. Its own reaches 150 and takes 200.
- In the 4th tick the map's pictures change for the ruin's. A picture whose
  name begins with a dash is hidden until then.

## Winning

- A mission is lost as soon as one of the player's men is dead.
- The first is won when the station is gone, 50 ticks after it blew up, with
  all three men alive. Nobody has to leave.

## A sector's flags

| Flag | Means |
|---|---|
| 1 | it slopes |
| 2 | it lies over another |
| 4 | nobody passes |
| 8 | shut, as a door's |
| 16 | stops every look |
| 32 | it has a current |
| 64 | its edges can be climbed |
| 256 | with 4: a guard's view is not drawn on it |

Its ground is 0 for land, 1 for shallow water, 2 for snow or sand, 3 for deep
water.

## How far it is checked

The missions' own starts are a test of the rules on seeing, since a mission
hardly begins with its men in sight. Of the 70 men of 18 missions, left
standing where they begin while the guards walk, 57 are seen by nobody in the
first minute. Put on the ground at random within 400 of there, three in four
are seen. The 13 are in missions 2, 4, 6, 13 and 15, and why is not known: a
prisoner is among them, and patrols that should still be indoors may be.

## Not in the engine yet

Of the first mission: hiding in its three houses, the truck, footprints in the
snow, folding the dinghy, the flames and the crater of an explosion, and what
the men answer.
