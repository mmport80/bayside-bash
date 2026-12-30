# Status

## Prototype (30 Dec)

Built: stage 1 as one long street (his house, the Lamb Chop green, Bayside station),
the touch stick and keyboard, auto-fire in the walking direction with aim help and
stepping back, all five guns, hits, the goo meter and overlay, the hit freeze, goo
ring and burst, placed and dropped bottles, drones, walkers and carriers, camera locks
at landmarks, chained waves, checkpoints with quiet help after three knockouts, J's
the train boss at Bayside (races past, stops, fans from its doors) and J's lever
finisher, a results screen with the tuning numbers, layered music and effects,
and the `?test=bullets` bullet test.

The title screen, and the ending: the family shouts the mothership off our parents'
roof, he walks to the door himself, blows out the candles with his goo still on,
then credits over the road home in daylight, then the results.

Stage 2 (30 Dec): the station to the shops at sunset, a wide car park with the church
as its landmark fight, turret pods (rings of 8), trolleys that roll across and stop
bullets both ways, and the saucer on the shops' roof (rings with a gap that moves,
then trolleys down lanes that flash first). C floats down in a bubble and sends a
row of trolleys up to knock it off the roof. Both bots finish both stages.

Stage 3 (30 Dec): the shops to the school at dusk, detours round piles of cars,
mimics (a dead alien that twitches, then wakes within 60 px with a burst of 5), and
the teacher in the school yard. She calls the roll: one pupil at a time fires a fan,
faster as she tires, then she throws chalk. Pupils block his shots, so he shoots
through the gaps. A floats down and rings the bell, and the pupils stampede her off.
Both bots finish all three stages.

Stage 4 (30 Dec): the school to our parents at night, hedges and garden walls as
cover, car piles, and every alien mixed, with more mimics. The mothership sweeps over
our parents' roof in three phases (fans, rings with a gap, then both more slowly),
clearing bullets between them; then the ending's shout is the finisher. A knockout
keeps the phase he reached. Both bots finish all four stages.

Helpers (30 Dec): whoever was freed last walks beside him. In stage 2 J blows his
whistle every 20 s once bullets are about, and a toy train runs across just above
him, sweeping them up. In stage 3 C saves him from one knockout, leaving him on 4
hits. In stage 4 A points at sleeping mimics within 120 px.

Sound and settings (30 Dec): a tune per stage, from Am in the afternoon to Cm at
night, and a faster one for every boss fight, each with one layer per hit. Effects
for J's whistle, C's save and a waking mimic. The pause screen switches music and
sound on and off; the settings and the stage reached are kept in localStorage, so the
title offers to go on from the last stage (or start again). The ending clears it.

Not built yet: hard mode,
gamepad, settings and saves.

## Where the code differs from the doc

- The train is hit at its open doors only; a stun ends the fight, then J's bubble appears.
- Aliens beam down over half a second before they can shoot or be shot.
- A fire is cancelled, not delayed, if he is within 24 px or the bullet cap is reached.
- The ending follows the last finished stage (stage 4), as the schedule allows,
  and all the family is there.
- Credits run over the stage 1 street; the results come after them.
- The saucer's trolleys roll straight down; the car park's roll across.
- He keeps his goo from one stage to the next.
- A knockout in a boss fight starts the boss again at full health, except the
  mothership, which keeps the phase he reached.
- Aliens more than 16 px below the screen are gone, so none is left behind.
- Every attack is within the fairness rules: bullets 45 to 70 px/s, warnings of at
  least 0.4 s (checked by a script, not a test).
