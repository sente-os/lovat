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

## The sapper's, the sniper's and the spy's

How many rounds a man has for his rifle, his machine gun and his grenades is in
the mission. A weapon with none left is gone from his knapsack, until a box
gives him more.

| What | Reach | Harm | Heard | Ticks until the next |
|---|---|---|---|---|
| Rifle | 1000 | 100 | not at all | 10 |
| Grenade | 300, at its middle | 200 to all within 150 | 1200 | |
| Bomb, of either kind | | 250 to all within 200 | 1200 | |

- **Rifle**: 6 ticks to draw. While he holds it the sniper is half as tall. Only
  the ground and what stands on it are in its way, never another man.
- **Grenade**: thrown over anything, a wall or a house. It bursts at the end of
  the throw, 12 ticks: there is no flight. A wall shelters from its blast.
- **Bombs**: laid beside him in 14 ticks, and lifted in as many, by the sapper
  alone. One with a clock burns 200 ticks; one lifted begins again when it is
  laid again. The others wait for the detonator, which sets off the oldest, one
  at a time, however far off. A shot, a blast or a wheel sets off any bomb on
  the next tick. How far from him one is laid is a guess: 20.
- **Trap**: laid as a bomb is. It kills the first soldier who treads on it, and
  never one of the player's men. Then it is shut until it is lifted and laid
  again.
- **Uniform**: the spy finds it on the map, or begins in it. It goes on at once,
  if nobody sees him. In it no soldier knows him, except while he holds his
  pistol, knife or syringe, carries a body, or is using his hands; one who sees
  him then takes it from him, with a shout heard 300 away. He can't take it off.
- **Insignia**: in uniform, from 40 away. The soldier, with all of his patrol if
  he has one, stands, looks at the spy and sees nobody, until 10 ticks after the
  spy stops. A hit or a noise frees him. A gunner does not listen.
- **Syringe**: as the knife, but 12 ticks long; the man is dead on the 10th.
- The spy carries bodies too.
- **Boxes** hold rounds for the rifle, a machine gun with 50 rounds, or bombs,
  each for whoever can use them, once.

## Hiding and luring

- The decoy is put down beside him, and turned on and off from anywhere. While
  on, it is heard in every tick. Who comes to it stares at it for 400 ticks.
  A patrol shoots it the third time, and its switch is gone with it.
- The Green Beret buries himself on ground of kind 2 alone, in 60 ticks. The
  Marine dives where all of him is over water, in 40. Then neither is seen.
- One who is seen at it is not hidden. That is the manual's word; that he is
  hidden as soon as nobody sees him is the engine's guess.
- How fast the Marine dives is not known. The engine has him at 2.5.

## Climbing

- The Green Beret alone climbs, at an edge of a sector with flag 64, or
  between two that the last list of the mission's `.SEC` file names as a pair.
- The pointer is the ice axe, `C_PICO`, over the side of a wall he can climb,
  with nothing in hand. A click there sends him to the wall at that place, to
  its foot, or to its top where he is nearer to that in height, and over it. A
  double click runs there; ours walks.
- That a side facing away from whoever looks at the map gets no axe is a guess.
- The axe stays while he is on the wall: read off a picture of the original.
- The thing `IT_PIOLET` is in his knapsack in missions 2 and 4 alone, and does
  no more than the pointer does by itself.
- Ours also takes him over a wall where he is sent to a place that has no other
  way to it.
- Up, he does 2 a tick until his head is 15 over the edge, then 4, then 5 ticks
  over it. Down, he backs over it, then does 4 for the first 15, then 3.

## Vehicles

`AcPilotaje` makes a thing one: `TIPOVEH` is `BALSA` on water, which the Marine
alone rows, and `TIERRA` on land, which the Driver alone drives. `.INFO` lists
its places, the first the driver's.

- It goes at `NORMALVEL`, 5 unless said, and at `FASTVEL`, 10 unless said, after
  a double click. `VELMAX` is only for one that nobody has sent anywhere.
- It goes straight at where it is sent: it finds no way round, and gives up once
  it has been stopped for 3 ticks.
- Nobody gets out of one that goes. He steps out on ground within 35 of its
  height, as far from its middle as he is wide and its furthest side is: at his
  own place's side first, then all round.
- The original lets a man out only by his photograph, which is all his knapsack
  shows in a vehicle or a house. In ours a click on the ground also does, but
  in a truck, where that is where to drive.
- A soldier who sees one in it shoots at once.
- Those in it are not seen if it lacks `AcVehDescubierto`. What would hit them
  hits the vehicle then.

**The dinghy** turns at 9.5 degrees a tick at most. Each of its sides is rowed at
5 at most, so it is no faster after a double click.

- The Marine folds an empty one with his hand, `INFLAR2` for 20 ticks, and has
  it in his knapsack then, as `IT_BALSA`.
- From there he puts it on the water before him, or as near to that as it has
  room, `INFLAR` for 20. He has to stand in water.
- Whatever hits an empty one punctures it, `PINCHAR`, and so does the death of
  the last man in it. Nobody gets into it then, and on deep water it has sunk in
  20 ticks, but folded and put out again it is whole.

**The truck** turns a degree a tick for each unit of its speed, 10 at most.

- Asked to turn by more it goes slower. That this is in proportion is a guess.
- It goes backwards to what is more than `ANGREV` off, 110 in the first mission,
  and further than half its size.
- It goes where it fits: on no water, up a step of 12.3 at most, and down one of
  20.5.
- At 7.5 and more, the half of its two speeds, it runs over whoever is in its
  way, and takes `FUERZA` from him, 150. Slower, he stops it. That a barrel or
  another vehicle stops it at any speed is a guess.
- It blows up of `IMPACTOS`: 30 shots, or one blast. All in it die, it takes 180
  from all within 200, and its wreck stays.

**Any boat** lies on the water's own height, whatever height its file gives it.
That the original does so too is a guess: mission 18's rowing boat is otherwise
45 above the landing stage, and nobody could get out there.

- Of those who begin in one, who can steer it has the first place, in whatever
  order the file names them. A guess: mission 19 begins with the Marine last.
- One gets in from as far off as one gets out.
- It turns on the spot for as long as it has to.

**The submarine** of mission 5 has two torpedoes. It stops, turns 3 degrees a
tick, and fires within 2 of its mark.

- A torpedo runs at 8 a tick, and bursts on what it touches, on a bank, or where
  it was aimed; that this last is its end is a guess. The burst takes 100 from
  all within 60, as a bomb does.

**What flies** does so once the mission is won, with the men in it.

- The aeroplane of mission 4 gains 20/70 a tick for 70 ticks along the ground,
  then climbs to 130. It stops at the x of `PUNTOFINAL`.
- The autogyro of mission 6 goes 3 a tick up for 25 ticks, 5 a tick along for
  150, and 5 along and 7 up for 25.

**A ladder** is climbed from either end, whichever one can get to.

**A train** gains a quarter a tick up to its route's speed, and whistles as it
passes 9.

- Faster than 1, it has the soldiers within 400 ahead run out of its way, to 50
  from the line and 15 at the least, and stay there for 60 ticks; but not one
  who is shooting.
- At 3.5 and more it takes `FUERZA` from whomever it touches. What it draws
  does so at 3 and more, and takes 200.
- Before a sleeper that is blown up it brakes by itself, and once under 1 it
  stands for good.

**A cabin or a mine cart** leaves by itself, `AUTOGO` ticks after somebody has
got in, straight for its other end, and waits there until they have got out.

**A gun that turns** does so at 5 degrees a tick, and shoots once it points
there. One that stands is held to `GIRO` each side of where it was put.

- A shell is there at once. It bursts at the first thing in its way, and takes
  100 from all within 60.
- A burst goes across its arc, a bullet a tick: 100 from each of ours, 30 from
  each of theirs, and neither hits its own side.

## Dogs

The four of mission 17. One sees farther to each side than a man.

- He keeps to his master, `AMO`, and runs at 5 a tick; at half that in water.
- He barks at whom he sees, every 5 to 30 ticks, which soldiers hear.
- While his master lives he runs between the two, 100 from his master, and
  stands there. A shot that he hears, a hit, or too much seen moving rouses him.
- Roused, or without a master, he attacks: he leaps from 85 away, at 7 a tick,
  bites for 25, runs on past by 85, and comes round again.
- He gives up 10 ticks after he has lost sight of him.
- One with `LADRADOR` only barks, and stays where he is.

## What explodes

- A barrel blows up in the tick after anything but a blade or a harpoon harms
  it. Its blast takes 20000 from all that it touches within 100, the player's
  men among them.
- A blast goes in a straight line from 40 over the ground to the top of the
  target's nearest side. Higher ground stops it, and flag 16 does not.
- The station blows up of one blast. Its own reaches 150 and takes 200.
- In the 4th tick the map's pictures change for the ruin's. A picture whose
  name begins with a dash is hidden until then.
- The ship of mission 5 goes hole by hole, the first 15 ticks after the blast
  at its bow and the next 12 after one another, and sinks by a pixel every
  second tick, 80 in all. The order, the pace and the depth are guesses.
- What is not on the list `CHOC` and has `DETECTAEXPLOSION 0` feels no blast,
  and goes off when the mission says so: the later holes of that ship, and the
  fires of mission 3's dam. What that list means is a guess.
- Of all the sleepers and weak points that one blast reaches, the nearest alone
  breaks. It is in the middle of the one picture of the map that changes with
  it.
- The pictures of what is blown up have a dash before their names in the
  archives, which a script may leave out. Some that a script asks for the game
  does not have: nothing is shown for them.
- A barrel leaves a crater, `BOQUETET`, but not on water.
- A station burns for `TIEMPO` ticks and so does a truck: a flame, `FUEGO`,
  begins in each, and burns for 20. Where each is, is a guess.

## The wire of mission 3

Three fences have a current, which one switch turns off and on. While it is on
sparks run along them, and one of the player's men who crosses takes 20.
Soldiers are never hurt.

`MAPA0003.POL` holds the parts of the map's picture where a fence can be cut,
each with its kind, 1. With the cutters in hand the Sapper goes to the piece of
fence that is clicked and cuts it at once, for good, if the current is off; if
not, nothing happens. Under each piece the ground has a small sector of its own,
shut until then, where the picture `ALMR0000` has its hole. That picture is
drawn for a fence that rises to the right. Ours turns it round for the others.

How sparks look is a guess, there and along the cables of mission 16.

## The siren

The first alarm of a mission starts it, once: at 0.75 of full volume, 0.0015
less each tick, so for 25 seconds, and as loud wherever one looks.

## Footprints

- A man on foot leaves a print in snow every 5 of his way, and a truck under
  each wheel. They fade to white over 500 ticks.
- A soldier follows those of the player's men. He sees one for every 80 of the
  way, or after 40 where it bends by more than 10 degrees, and heeds it only if
  it is newer than all he has seen of that man.
- One who leaves his round goes 50 on from it the way it points, then looks to
  four sides. Another looks that way for 125 ticks. A body, a sound or an enemy
  draws either more.

A print here is three pixels, in the original's colours. How they lie is a
guess, and so is that he walks there and does not run.

## Winning

- A mission is lost as soon as one of the player's men is dead, 100 ticks after
  none is left alive and free, or 100 ticks after the vehicle to escape in is
  destroyed. It is lost too if they leave without one who is still a prisoner.
- The first is won when the station is gone, 50 ticks after it blew up, with
  all three men alive. Nobody has to leave. Mission 17 waits for its explosions
  as well.
- Each other ends with all of them in the vehicle its file names, where the file
  says, once every goal is gone. In ten of them one sees it drive, sail or fly
  off first.
- A training mission is won once the first man stands where its file says, with
  its goals gone.
- The game's own words say why it was lost, and what merit it earned: 3 at most.
- The player's rank is all their merit divided by 6, 10 at most. The mission
  before the last asks for rank 5: below it the last is given to another
  officer, and the campaign ends there until more merit is earned. That the
  merit just earned counts is a guess.

## What one mission alone does

No script says these: the original's program does them.

| Mission | What happens |
|---|---|
| 2 | The bridge `ARCO` falls with who is on it; the canvas of each tent, once burnt, hides nobody |
| 3 | The switch turns the fences' current off and on. Blow the dam at any of its five points: the nearest fire burns there, once, and when it is out the truck comes |
| 4 | The gate, opened or blown up, frees the pilot. The first of our men in the tank raises the alarm |
| 5 | The tank and the patrol boat are not there before the alarm |
| 7 | The truck comes once the gun is gone |
| 8, 9 | It comes once the first goal is gone |
| 10 | Each switch that an engineer throws sets off a charge, and with any of them the mission is lost |
| 11 | The same charges are the goals |
| 12 | There is fire to walk into only while the petrol burns |
| 15 | The tunnel falls in. Its second patrol goes on its round at the event it sends |
| 16 | The general flees at the alarm, from house to car, and the mission is lost if he gets away |
| 17 | The sleepers fall one by one. The switch turns the belt round: 1 a tick one way, 3 the other, gaining a twentieth a tick |
| 20 | Each rocket that is gone opens a way |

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

## The screen

All in pixels, for a screen W wide and H high. The pictures are in
`DATOS/RECURSOS/BMPS/SYSTEM/`. Where it isn't said to be a guess, or ours, it
was read in the original's program.

**What lies over what**, from the bottom: the map; the bar and the strap; the
faces; the notebook; the knapsack, the things on it and the buttons. The bar
and the strap are beside the map, not over it.

- The top bar is at 0, 0: `BARRA01.BMP`, and `BARRA02.BMP` right after it, 45
  high. They and the strap come in a set a screen size, `GLOBAL/640X480.WAD`,
  `800X600.WAD` and `1024X768.WAD`. Ours has windows of any size: it takes the
  largest set that fits, and repeats the second picture for as long as the
  window goes on.
- The faces stand on it from 5, one in every 65. A face has ten pictures: the
  first is grey and turned away, the eighth in colour, looking at the player,
  and the tenth a skull. He turns through them once he is led, and back once
  he isn't. How fast is a guess.
- The red of a man's health is 47 into his frame, 37 high when he is well, and
  ends 39 down.
- The buttons on the bar are in `GLOBAL/GLOBAL.WAD`. With x where `BARRA02`
  begins: lie down, `AGACHAR`, at x + 15, 14; stand up, `DEPIE`, at x + 65, 0.
  On the screen of 1024 that is where a sixth face would be, and ours moves
  them right of the last face. The eye, `P_OJOAL0`, is at the right end of the
  bar; the camera, `CAMARA`, is 70 left of it, and the question mark,
  `INTERROG`, 100 left of it and 5 down.
- The strap, `BARS0000.RLE` and `BARS0001.RLE` under it, 36 wide, runs down
  the right edge from 45, whether or not anybody is led.
  The inner 6 of it are clear but for the buckles, and ours shows the map
  there.
- The knapsack, `MOCHILA.RLE`, 112 by 149, is in the bottom right corner while
  somebody is led. Tab moves it, the strap and the notebook to the left; the
  knapsack and the strap are then mirrored, and so are the places of the
  things, but not their pictures.
- Each thing lies at a place of its own, from the knapsack's top left corner:

| Thing | At | Thing | At |
|---|---|---|---|
| `IT_MANO` | 50, -66 | `IT_PISTOLA` | 59, 46 |
| `IT_CUCHILLO` | -7, 7 | `IT_METRALLETA` | -12, -2 |
| `IT_ARPON` | 16, 6 | `IT_BALLESTA` | 60, 27 |
| `IT_SEGNUELO` | -9, 48 | `IT_ACTSENUELOON`, `OFF` | 8, 79 |
| `IT_TRAJEBUZO` | 57, 85 | `IT_BALSA` | -23, 52 |
| `IT_CAMUFLARSE` | 60, 90 | `IT_BOTIQUIN` | 42, -12 |
| `IT_PIOLET` | -8, 27 | `IT_LLAVE` | 17, 32 |
| `IT_GRANADA` | 20, 45 | `IT_BOMBATIEMPO` | 8, 118 |
| `IT_ACTIVADOR` | -8, 79 | `IT_CARTUCHO` | 71, 45 |
| `IT_LANZALLAMAS` | 31, -13 | `IT_FUSIL` | 71, -165 |
| `IT_MIRILLA` | 0, 12 | `IT_INSIGNIA` | 8, 52 |
| `IT_UNIFORME` | -23, 52 | `IT_ALICATE` | 67, 11 |
| `IT_JERINGUILLALETAL` | 68, 56 | `IT_CEPO` | -8, -13 |
| `IT_CARA`, a man's photograph | 4, -120 | | |

- Which thing lies over which is a guess: in the order of the mission's script.
- A thing has a line round it while the mouse is over it, and other colours
  while it is pressed: its file has a second palette, whose name begins with
  `P_`. That what is in hand stays in them is a guess.

**The map notebook** is at the side, 47 down. Put away, a fifth of its width
shows, or 13 hundredths of one that is wider than it is high.

- A click on it brings it out, and then a click on it moves the view there. It
  stays while the mouse is over it, and slides back once the mouse is gone.
- It slides by 5 hundredths of its width in the first tick and 5 more in each
  after, up to 40.
- The mission's script has it in `.MAP`: `.BITMAP`, its picture in
  `LIBRETAS/`; `.SCALE`, how small the map is on it; `.XY`, where the map
  begins on it.
- It shows the player's men in blue, 0, 0, 255, soldiers in red, 255, 0, 0,
  each a cross of five pixels, and what is seen as a rectangle, whose colour
  isn't known: green is a guess.
- A red circle is drawn round what is to be blown up, in seven pictures,
  `CIRC0000` to `CIRC0006`. Ours shows the last alone, and where its middle is
  was measured on the picture.
- Its folded corner, `DOBLEZ`, is 6 from its left and at its bottom. It opens
  the briefing's notes, as Ctrl+B does.

**The notes** are the page `MISC/MBRIEFMA.BMP`, in the middle of the screen,
with the words that `.BRIEFING` names, `MB00.STR` for the first mission.

- `DATE`, `PLAC` and `TITL` are 110, 125 and 140 down, with their labels at 90
  from `GLOBAL.STR`, and themselves at 150. The lines `0000` and on are at 90
  from 180 down, 12 apart, at most 25 of them, until one is `%k`.
- The letters are `COMANDO.FNT`: red for the labels, black for the rest, on
  205, 210, 163.
- Ours shows them as a mission begins, adds a line that names the keys, and
  waits while they or the help are there. What closes them in the original
  isn't read: in ours any key or click does.

**The help** is nine pages of the game's own, `HELPMENU.BMP` and `HELP01` to
`HELP08`, behind F1. They name some keys ours doesn't have yet.

**Choosing men.** The number keys choose a man by who he is: 1 the Green
Beret, 2 the Sniper, 3 the Marine, 4 the Sapper, 5 the Driver, 6 the Spy, 7 a
guest; 0 nobody. A click on a face leads him alone, or nobody where he was
led; with Control it adds him, or takes him away.

- By his key or his face, the view goes to him where he is out of sight: at
  once, with him in the middle, and not by gliding there. In sight, it stays.
- Choosing anybody, in any way, ends the camera's following.
- The view glides from man to man in the briefing alone.

**The eye, the camera and the question mark** each change the pointer for the
next click.

- The eye shows the view of the guard it is clicked on, as Shift-click does. A
  right click on the eye shows no view again.
- The camera goes with whoever it is clicked on, as Alt-click does. A sign at
  the lower left, `CAMAESQU`, says so, and a click on it, or Alt-click on the
  ground, lets go.
- The question mark tells what something is called. The names are in
  `GLOBAL.STR`, and those of parts of the map in the file that `.BOXTOOLTIP`
  names: left, top, width, height and the name's key. Ours names whatever is
  under it at once, and a thing on the panel also when the mouse rests there
  for half a second.

**The pointer** is an arrow, `C_FLECHA`, where a click does nothing on the
map and over the panel; `C_TIERRA` where those who are led would walk,
`C_AGUA` where they would row, and `C_USAR1` on a vehicle they would get into.

**The view begins** at the mission script's own `.XY`, on the map's picture.
That this is its middle is a guess.

**Zooming.** Plus brings the map nearer and minus further for as long as it is
held, and star shows it at its own size again.

- A tick adds or takes 0.1 of the map's own size, 0.02 with Control, 0.25
  with Shift and 0.4 with both; half of that while it is smaller than its own
  size.
- It is at most 3.4 times its own size, and never so small that it doesn't
  fill the screen. What is in the middle stays there.
- Each pixel of the screen is the one of the map that is under it: nothing is
  smoothed. What lies over the map, as the bar, keeps its size.
- The original takes the keys of the number pad. Ours takes those of the row
  of digits too, as many keyboards have no pad.
- How fast the view scrolls at another size is a guess: as fast on the screen.

## What the men say

The sounds are in `SONIDO/WAVE/ESA`, as `GBMV02`: two letters for the man, two
for when he says it, and a number from 01.

| Letters | The man | Letters | When |
|---|---|---|---|
| `GB` | `COMANDO` | `SE` | he is chosen |
| `SN` | `FRANCOT` | `MV` | he is told to walk somewhere, and can |
| `MA` | `LANCHERO` | `NM` | he is told to do anything else |
| `SA` | `ARTIFIC` | `IM` | he can't |
| `DR` | `CONDUC` | `SD` | he is wounded |
| `SP` | `ESPIA` | `DI` | he dies |
| `PI`, `PR` | `PILOTO`, `PRESO` | | |

- Only one line is heard at a time. What would be said meanwhile is not, but
  that one who dies breaks off his own.
- The second click of two, which makes him run, is not answered again.
- A man has up to four sounds for each. They come in a fixed order of 16: 1, 2,
  3, 4, 2, 4, 1, 3, 4, 2, 3, 1, 3, 1, 4, 2, passing over those he hasn't. Each
  man begins one further on in it, in the order of the table, down its first
  column, then its last row.
- One of the player's men who is wounded says so, and `HERIDO` is the others'.

## Houses

- A thing made of the macro `CASA` is a house's door, at the place where men go
  in and come out. The map shows the house itself.
- It is a prison where its `CARCEL` is 1, a barracks where its
  `NUMREGENSOLDIERS` is over 0, and else a place to hide in. The player's men
  can go into the last alone, 20 of them at most, and nobody who carries
  something.
- `BOXSELECCIONREL` is where a click is on it, from its place on the map's
  picture: left, top, width and height. -15, -55, 31 and 50 where it isn't
  given.
- The door opens in 6 ticks once someone is at it, stays open for 5 after the
  last has gone through, and shuts in 6.
- Inside, one isn't seen and nothing hits him; he can't shoot, and can stay
  as long as he likes. With him chosen, any click on the ground is an order to
  come out and go there.
- A soldier who leaves his round, and who saw one of the player's men go in,
  goes in after him. With a soldier in the house, each of the men there is shot
  for 30 in every fifth tick. He comes out once there are none, and looks to
  all four sides. That he stays for a second at least is a guess.
- A barracks has `NUMREGENSOLDIERS` soldiers in reserve. Once a patrol whose
  house it is, and which may be made again, is all dead, as many come out of it
  anew, while the house keeps one.
- A prisoner is the player's to lead once one of their men has opened the door.
- `TOKENCASA` names the building the door is of. When that blows up, whoever is
  inside dies, and the house is gone.

## What the player is shown

All from the manual. One guard's view is shown at a time. That of one who finds
a man of the player's lights up unasked. Shift-click on the ground leaves a red
mark, and the view of the first guard whose eye passes over it lights up then;
the right button on the eye ends both. Ours draws the mark as a cross, a guess.

What a guard sees is green, 2, 188, 111 near him and 7, 103, 90 further off; on
the pale ground of missions 4, 8, 9 and 15 it is orange, 210, 110, 2 and 107, 76,
1. It stays so while he watches somebody.

F2 to F7 divide the screen into several views, each key again into another
arrangement of as many. One is active, with a red line round it: a click on
another makes that one active and does no more. Each can follow somebody of its
own. How many views each key gives is a guess, and so is how they lie, but for
five: a picture of the original has three over two.

Two preferences change how it is played. With one the player's men stand still
when a soldier tells them to halt, until they are told something else; without
it, as it is at first, they go on. The other is a warning by flashes: in ours
the face of one who is hurt, or whom a soldier begins to hold at gunpoint, has a
red edge for a second and a half. Where the original flashes is not known.

## Kept games

The game's own manual says it: Ctrl+S keeps the game quickly, without a name,
and Ctrl+L takes that one up, as does New game's Load quick saved game; Save
game has slots, each given a name. Once a mission is lost, Q does it too, whose
key and words are in `GLOBAL.STR`. How many slots there are is a guess: eight.

Ours are files of our own, not the original's. Each holds what has changed since
the mission began, in words; the rest is read from the game's files again. A
game taken up goes on as the one it was kept from would have, tick by tick:
tried after half a minute of every mission with an alarm raised, and compared 40
seconds on.

## Passwords

A mission won gives a password for the next: the mission, the merit so far and a
level, hidden in five characters, the last of which is there to find mistakes.
How they are formed was learnt from the original's program, and ten that a
magazine printed in 1998 are read rightly by ours. So the original takes ours,
and ours the original's. We don't look at the level. The original knows only the
sum of the merit, so ours shares it out among the missions before.

## Users

Options takes a name, and each has their own settings, missions and kept games.
Ours are in folders of their own under `users`, and who gives no name has the
game's. It is asked between missions alone.

## Playing together

As the manual and the game's own words have it: up to six play one mission, over
TCP/IP. They write the server's address and their name. The host alone chooses
the mission, keeps it and takes it up again. Each chooses men to lead, at least
one, and it can't begin before every man is led, nor with one player. A man can
be left and taken during the mission. Where a player leaves, the rest have to
take the men they led before it goes on.

What is ours:

- The original's server is a program of its own, and the first to connect is the
  host. Here the host's own game is the server.
- Every computer plays the mission itself. The host says twenty times a second
  that a tick goes by, and which orders come before it, so all carry out the same
  ones at the same time. Every five seconds it sends a sum of its world, and the
  whole of it to whoever has another.
- All wait for a computer that is more than three seconds behind; after twenty
  seconds it is out.
- The original keeps out whoever answers slowly. Here nobody is kept out.
- All twenty missions can be chosen, whatever each player has won, and a mission
  won together earns nothing. Both are guesses.

## How far it is checked

The missions' own starts are a test of the rules on seeing, since a mission
hardly begins with its men in sight. Left standing where they begin for a minute
and a half, they are seen by nobody in 16 of the 19 missions after the first. Two
are seen in mission 2, one in 11 and all five in 19, each by a guard who comes by
on his round and from over 600 away, where one who lies down is not seen.

Each mission from 2 to 20 has been won by a script in the study, with the guards
blind, and some of its goals blown up without a bomb laid there. So each can be
finished; how hard the guards make it has been tried in the first two alone.

## Not in the engine yet

Of the dinghy: that soldiers shoot an empty one. It should follow from its
keeping the side of whoever was last in it, and is not tried.

Of houses: the door's own picture where a map has one.
