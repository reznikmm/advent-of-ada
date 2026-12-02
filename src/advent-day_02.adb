with Ada.Text_IO;

procedure Advent.Day_02 is
   type Color is ('r', 'o', 'y', 'g', 'b', 'v');

   function Pred (Value : Color) return Color is
     (if Value = 'r' then 'v' else Color'Pred (Value));

   function Distance (Left, Right : Color) return Positive is
     (if Left = Right then 6
      elsif Left > Right then 6 - Distance (Right, Left)
      else Color'Pos (Right) - Color'Pos (Left));

   Pattern : constant String := "roygbv";

   function To_Color (Char : Character) return Color is
   begin
      for J in Pattern'Range loop
         if Pattern (J) = Char then
            return Color'Val (J - 1);
         end if;
      end loop;
      raise Constraint_Error;
   end To_Color;

   Line    : constant String := Ada.Text_IO.Get_Line;

   Count : array (Color) of Natural := [others => 0];
   Cursor : Color := 'r';
   Prev   : Color := 'r';
   Result : Natural := 0;
begin
   for Item of Line loop
      Count (To_Color (Item)) := @ + 1;
   end loop;

   while Count /= [Color'Range => 0] loop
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
