with Ada.Text_IO;

with SPARK.Containers.Formal.Vectors;
with SPARK.Containers.Formal.Ordered_Sets;

procedure Advent.Day_01
--  with SPARK_Mode
is

   type Element_Count is range 0 .. 2000;
   subtype Element_Index is Element_Count range 1 .. Element_Count'Last;

   type Element_Value is range 1 .. 999;

   package Value_Vectors is new SPARK.Containers.Formal.Vectors
     (Index_Type   => Element_Index,
      Element_Type => Element_Value);

   package Value_IO is new Ada.Text_IO.Integer_IO (Element_Value);

   type Map_Item is record
      Count : Element_Count;
      Value : Element_Value;
   end record;

   function "<" (Left, Right : Map_Item) return Boolean is
     (Left.Count < Right.Count
        or (Left.Count = Right.Count and Left.Value < Right.Value));

   package Count_Sets is new SPARK.Containers.Formal.Ordered_Sets
     (Element_Type => Map_Item);

   Vector : Value_Vectors.Vector (2000);
begin
   while not Ada.Text_IO.End_Of_File loop
      declare
         Element : Element_Value;
      begin
         Value_IO.Get (Element);
         Value_Vectors.Append (Vector, Element);
      end;
   end loop;

   declare
      Counts : array (Element_Value range 1 .. 999) of Element_Count :=
        [others => 0];
      Set : Count_Sets.Set (999);
      Cursor : Count_Sets.Cursor;
      Result : Positive;
   begin
      for Item of Vector loop
         Counts (Item) := @ + 1;
      end loop;

      for J in Counts'Range when Counts (J) > 0 loop
         Count_Sets.Insert (Set, (Counts (J), J));
      end loop;

      Cursor := Count_Sets.Last (Set);
      Result := Positive (Count_Sets.Element (Set, Cursor).Value);
      Cursor := Count_Sets.Previous (Set, Cursor);
      Result := @ * Positive (Count_Sets.Element (Set, Cursor).Value);
      Cursor := Count_Sets.Previous (Set, Cursor);
      Result := @ * Positive (Count_Sets.Element (Set, Cursor).Value);
      Ada.Text_IO.Put_Line (Result'Image);

      Cursor := Count_Sets.First (Set);
      Result := Positive (Count_Sets.Element (Set, Cursor).Value);
      Cursor := Count_Sets.Next (Set, Cursor);
      Result := @ * Positive (Count_Sets.Element (Set, Cursor).Value);
      Cursor := Count_Sets.Next (Set, Cursor);
      Result := @ * Positive (Count_Sets.Element (Set, Cursor).Value);
      Ada.Text_IO.Put_Line (Result'Image);
   end;
end Advent.Day_01;
