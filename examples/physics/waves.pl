% PARTICLES AS WAVES, for the solver of the wave equation (`wave_level`, `wave_part`, `wave_through`).
% Written by hand for this project, not read from a book: the solver computes, these clauses only name things.
% The names `mass`, `spring_constant`, `energy_of_photon` are those of the books, so `find` joins them.
% The equation knows nothing of relativity: a law that tells or takes an energy holds far below the rest energy, m c^2.

:- effect(holds/1, said).
:- same(mass, mass_of_electron) when holds("the only mass here is the mass of electron").
% not known everywhere: in a question about light and metals it opens ways that are not asked for
:- default(mass_of_electron = 0.00000000000000000000000000000091093837[kg])
  when
    holds("the question is of an electron in a well or a box, on a spring or before a barrier, and no other mass is told")
  @ said("measured", "CODATA").

:- solver(level_in_box(mass:"kg", width_of_well:"m", level_number:"1", energy_of_level:"J"),
    facts([mass, width_of_well, level_number]))
  when holds("a particle is held in a box or a well whose walls it cannot pass, infinitely high"),
    energy_of_level < 1/100 * mass * speed_of_light^2.
level_in_box(M, L, N, E) :- wave_level(well([piece(0[m], L, 0[J])], wall, wall), M, N, E)
  @ said("the wave of a particle in a box is zero at its walls", "waves").

:- solver(level_in_finite_well(mass:"kg", width_of_well:"m", depth_of_well:"J", level_number:"1",
    energy_of_level:"J"), facts([mass, width_of_well, depth_of_well, level_number]))
  when holds("a particle is held in a well of finite depth, its energy counted from the bottom"),
    energy_of_level < 1/100 * mass * speed_of_light^2.
level_in_finite_well(M, L, V, N, E) :- wave_level(well([piece(0[m], L, 0[J])], V, V), M, N, E)
  @ said("outside a well of finite depth the wave dies away", "waves").

:- solver(level_of_oscillator(mass:"kg", spring_constant:"N/m", level_number:"1", energy_of_level:"J"),
    facts([mass, spring_constant, level_number]))
  when holds("a quantum particle is held by a spring or a force that grows with the distance, the lowest level is 1"),
    energy_of_level < 1/100 * mass * speed_of_light^2.
level_of_oscillator(M, K, N, E) :- wave_level(field("1/2 * k * x^2", [k = K]), M, N, E)
  @ said("the energy of a spring, 1/2 k x^2, in the wave equation", "waves").

:- solver(photon_between_levels(mass:"kg", width_of_well:"m", initial_level_number:"1", level_number:"1",
    energy_of_photon:"J"), facts([mass, width_of_well, initial_level_number, level_number]))
  when holds("a particle in a box, its walls infinitely high, goes from one level to another by one photon"),
    energy_of_photon < 1/100 * mass * speed_of_light^2.
photon_between_levels(M, L, Up, Low, E) :- Up > Low, level_in_box(M, L, Up, A), level_in_box(M, L, Low, B),
    E is A - B
  @ said("the photon carries the difference of the two levels", "waves").

:- solver(photon_between_levels_of_finite_well(mass:"kg", width_of_well:"m", depth_of_well:"J",
    initial_level_number:"1", level_number:"1", energy_of_photon:"J"),
    facts([mass, width_of_well, depth_of_well, initial_level_number, level_number]))
  when holds("a particle in a well of finite depth goes from one level to another by one photon"),
    energy_of_photon < 1/100 * mass * speed_of_light^2.
photon_between_levels_of_finite_well(M, L, V, Up, Low, E) :- Up > Low, level_in_finite_well(M, L, V, Up, A),
    level_in_finite_well(M, L, V, Low, B), E is A - B
  @ said("the photon carries the difference of the two levels", "waves").

% before the barrier, where nothing holds it, all its energy is that of motion. Not said by `same`: the energy of a
% particle may be its total one too, which has the rest energy in it, and a link of that to a part is struck out
:- solver(tunnelling_by_motion(mass:"kg", kinetic_energy:"J", height_of_barrier:"J", width_of_barrier:"m",
    probability_of_passing:"1"), facts([mass, kinetic_energy, height_of_barrier, width_of_barrier]))
  when holds("a particle with this kinetic energy comes to a barrier as high at one end as at the other"),
    kinetic_energy < 1/100 * mass * speed_of_light^2.
tunnelling_by_motion(M, E, V, L, P) :- tunnelling(M, E, V, L, P)
  @ said("the wave goes through the barrier, and what passes is the probability", "waves").
:- solver(tunnelling_by_energy(mass:"kg", energy:"J", height_of_barrier:"J", width_of_barrier:"m",
    probability_of_passing:"1"), facts([mass, energy, height_of_barrier, width_of_barrier]))
  when holds("a particle with this energy comes to a barrier as high at one end as at the other"),
    energy < 1/100 * mass * speed_of_light^2.
tunnelling_by_energy(M, E, V, L, P) :- tunnelling(M, E, V, L, P)
  @ said("the wave goes through the barrier, and what passes is the probability", "waves").
:- solver(thrown_back(probability_of_being_thrown_back:"1", probability_of_passing:"1"),
    formula("probability_of_being_thrown_back = 1 - probability_of_passing"))
  when holds("a particle that comes to a barrier either passes or is thrown back")
  @ proved("what does not pass is thrown back", "waves").
:- solver(tunnelling(mass:"kg", energy_of_particle:"J", height_of_barrier:"J", width_of_barrier:"m",
    probability_of_passing:"1"), facts([mass, energy_of_particle, height_of_barrier, width_of_barrier]))
  when holds("a particle comes to a barrier as high at one end as at the other"),
    energy_of_particle < 1/100 * mass * speed_of_light^2.
tunnelling(M, E, V, L, P) :- wave_through(well([piece(0[m], L, V)], 0[J], 0[J]), M, E, P)
  @ said("the wave goes through the barrier, and what passes is the probability", "waves").

:- solver(stays_in_level(level_number:"1", initial_level_number:"1"), formula("level_number = initial_level_number"))
  when holds("the particle stays in one level, and no photon is given out or taken in")
  @ proved("the level a particle does not leave is the one it was in at the beginning", "waves").
:- solver(place_in_box(width_of_well:"m", level_number:"1", beginning_of_region:"m", end_of_region:"m",
    probability_of_finding:"1"), facts([width_of_well, level_number, beginning_of_region, end_of_region]))
  when holds("a particle is in a box whose walls it cannot pass, places counted from one of the walls").
% where it is found does not depend on how heavy it is
place_in_box(L, N, A, B, P) :- wave_part(well([piece(0[m], L, 0[J])], wall, wall), 1[kg], N, A, B, P)
  @ said("the square of the wave is the probability of finding the particle there", "waves").
