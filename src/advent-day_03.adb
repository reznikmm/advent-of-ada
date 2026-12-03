with Ada.Containers;
with Ada.Text_IO;

with SPARK.Containers.Formal.Hashed_Sets;

procedure Advent.Day_03 with SPARK_Mode is
   use type Ada.Containers.Count_Type;

   type Point is record
      X, Y : Integer range -400 .. 400;
   end record;

   function Hash (Value : Point) return Ada.Containers.Hash_Type is
      (Ada.Containers.Hash_Type'Val (abs Value.X * 511 + abs Value.Y));

   package Point_Sets is new SPARK.Containers.Formal.Hashed_Sets
     (Point,
      Hash);

   Limit : constant := 2000;

   Map   : Point_Sets.Set (Limit, Point_Sets.Default_Modulus (Limit));
   Row   : Natural range 0 .. 200 := 0;
   Count : Natural := 0;
begin
   while not Ada.Text_IO.End_Of_File and Row < 200 loop
      declare
         Line : String (1 .. 200) with Relaxed_Initialization;
         Last : Natural range 0 .. 200;
      begin
         begin
            Ada.Text_IO.Get_Line (Line, Last);
         exception
            when Ada.Text_IO.End_Error =>
               exit;
         end;

         Row := @ + 1;
         for J in 1 .. Last
           when Point_Sets.Length (Map) < Limit
         loop
            if Line (J) = '#' then
               Point_Sets.Include (Map, (J, Row));
            end if;
         end loop;
      end;
   end loop;

   for Y in 1 .. Row loop
      pragma Loop_Invariant (Count <= (Y - 1) * 8_000_000);

      for X in 1 .. Row when Point_Sets.Contains (Map, (X, Y)) loop
         pragma Loop_Invariant
           (Count <= (Y - 1) * 8_000_000 + (X - 1) * 40_000);

         for DX in 1 .. Row - X loop
            pragma Loop_Invariant
              (Count <= (Y - 1) * 8_000_000 + (X - 1) * 40_000
                          + (DX - 1) * 200);

            for DY in 0 .. Row - Y
              when Point_Sets.Contains (Map, (X + DX, Y + DY))
            loop
               pragma Loop_Invariant
                 (Count <= (Y - 1) * 8_000_000 + (X - 1) * 40_000
                             + (DX - 1) * 200 + DY);

               if Point_Sets.Contains (Map, (X + DX - DY, Y + DX + DY))
                 and Point_Sets.Contains (Map, (X - DY, Y + DX))
               then
                  Count := @ + 1;
               end if;
            end loop;
         end loop;
      end loop;
   end loop;

   Ada.Text_IO.Put_Line (Count'Image);
end Advent.Day_03;
