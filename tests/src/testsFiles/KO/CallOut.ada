procedure CallOut is
   procedure F(X : in Integer);

   procedure G(Y : out Integer) is
   begin
     F(Y);
   end;
begin
   null;
end;
