procedure WrongType4 is
  type A is range 0..10;
  type B is range 0..9;
  x : A := 1;
  y : B := 1;

begin
  x := y;
end WrongType4;
