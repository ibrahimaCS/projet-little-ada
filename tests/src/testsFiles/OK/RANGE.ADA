procedure Range is
  A : Integer range 0..1;
  B : Integer range 2..3;
  C : Integer range 4..5 := 10 - 4; -- warning: value not in range

begin
  A := B;  -- warning: value not in range
end Range;