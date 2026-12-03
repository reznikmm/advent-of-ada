with Ada.Text_IO;

procedure Advent.Day_02 with SPARK_Mode is
   type Color is ('r', 'o', 'y', 'g', 'b', 'v');

   function Pred (Value : Color) return Color is
     (if Value = 'r' then 'v' else Color'Pred (Value));

   function Distance (Left, Right : Color) return Positive is
     (if Left = Right then 6
      else (Color'Pos (Right) - Color'Pos (Left)) mod 6);

   Pattern : constant String := "roygbv";

   function Is_Color (Char : Character) return Boolean is
     (for some C of Pattern => C = Char);

   function To_Color (Char : Character) return Color
     with Pre => Is_Color (Char)
   is
   begin
      for J in Pattern'Range loop
         if Pattern (J) = Char then
            return Color'Val (J - 1);
         end if;
         pragma Loop_Invariant
           (for all K in Pattern'First .. J => Pattern (K) /= Char);
      end loop;
      raise Constraint_Error;
   end To_Color;

   Max_Length : constant := 1000;

   subtype Item_Count is Natural range 0 .. Max_Length;

   type Color_Counts is array (Color) of Item_Count;

   function Total (Value : Color_Counts) return Natural is
     (Value ('r') + Value ('o') + Value ('y')
      + Value ('g') + Value ('b') + Value ('v'))
   with Ghost;

   Line : String (1 .. Max_Length) with Relaxed_Initialization;
   Last : Natural;

   Count  : Color_Counts := [others => 0];
   Cursor : Color := 'r';
   Prev   : Color := 'r';
   Result : Natural := 0;
begin
   begin
      Ada.Text_IO.Get_Line (Line, Last);
   exception
      when Ada.Text_IO.End_Error =>
         return;
   end;

   for J in 1 .. Last when Is_Color (Line (J)) loop
      pragma Loop_Invariant (Total (Count) < J);
      Count (To_Color (Line (J))) := @ + 1;
   end loop;

   pragma Assert (Total (Count) <= Max_Length);

   while Count /= [Color'Range => 0] loop
      pragma Loop_Invariant (Result + 6 * Total (Count) <= 6 * Max_Length);

      if Count (Cursor) > 0 then
         Result := @ + Distance (Prev, Cursor);
         Result := @ + 6 * (Count (Cursor) - 1);
         Count (Cursor) := 0;
         Prev := Cursor;
      end if;
      Cursor := Pred (Cursor);
   end loop;
   Ada.Text_IO.Put_Line (Result'Image);
end Advent.Day_02;
