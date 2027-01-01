% What the text of the book says and the reading of it left out, put in by hand with the book's words.
:- default(acceleration_due_to_gravity = 9.8[m/s^2])
  when holds("it happens near the surface of the Earth: the question speaks of no other planet or place")
  @ stated("g: local acceleration due to gravity (on the earth’s surface, 9.8 m/s^(2))", "energy").
:- same(acceleration, acceleration_due_to_gravity)
  when holds("the body falls down freely: it is not thrown up, and nothing lifts, pulls or holds it").
