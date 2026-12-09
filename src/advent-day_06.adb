--  with Ada.Containers;
with Ada.Text_IO;

with SPARK.Containers.Formal.Vectors;
--  with SPARK.Containers.Formal.Hashed_Maps;

procedure Advent.Day_06 with SPARK_Mode is
   type Node_Id is range 1 .. 9999;

   package Node_Id_Vectors is new SPARK.Containers.Formal.Vectors
     (Positive, Node_Id);

   procedure Parse_Line
     (Text : String;
      Node : out Node_Id;
      List : out Node_Id_Vectors.Vector;
      Ok   : out Boolean)
   is
      Index : Positive := Text'First;

      function Peek return Character is
        (if Index in Text'Range then Text (Index) else ' ');

      procedure Expect (Next : Character) is
      begin
         if Ok and then Index in Text'Range and then Text (Index) = Next then
            Index := @ + 1;
         else
            Ok := False;
         end if;
      end Expect;

      procedure Expect_Digit (Value : out Node_Id) is
         Char : Character := Peek;
         Result : Natural := 0;
      begin
         while Char in '0' .. '9' loop
            Result := 10 * Result + Character'Pos (Char) - Character'Pos ('0');
            Expect (Char);
            Char := Peek;
         end loop;

         if Result = 0 then
            Value := Node_Id'Last;
            Ok := False;
         else
            Value := Node_Id (Result);
            Ok := True;
         end if;
      end Expect_Digit;

   begin
      Ok := True;
      Node_Id_Vectors.Clear (List);
      Expect_Digit (Node);
      Expect ('-');

      loop
         declare
            Next : Node_Id;
         begin
            Expect_Digit (Next);
            if Ok then
               Node_Id_Vectors.Append (List, Next);

               if Index <= Text'Last then
                  Expect (',');
               else
                  exit;
               end if;
            else
               exit;
            end if;
         end;
      end loop;
   end Parse_Line;

   type Link_Count is range 0 .. 4;
   subtype Link_Index is Link_Count range 1 .. 4;

   type Node_Id_Array is array (Link_Index range <>) of Node_Id;

   type Link_List (Length : Link_Count := 0) is record
      List : Node_Id_Array (1 .. Length);
   end record;

   type Link_List_Array is array (Node_Id) of Link_List;

   procedure Load (Map : out Link_List_Array) is

      procedure Append (From, To : Node_Id) is
         Value : constant Link_List := Map (From);
         Next  : constant Link_List := (Value.Length + 1, Value.List & To);
      begin
         Map (From) := Next;
      end Append;

   begin
      while not Ada.Text_IO.End_Of_File loop
         declare
            Line : String (1 .. 30) with Relaxed_Initialization;
            Last : Natural range 0 .. 30;
            Node : Node_Id;
            List : Node_Id_Vectors.Vector (2000);
            Ok   : Boolean;
         begin
            begin
               Ada.Text_IO.Get_Line (Line, Last);
            exception
               when Ada.Text_IO.End_Error =>
                  return;
            end;

            Parse_Line (Line (1 .. Last), Node, List, Ok);

            if Ok then
               for Item of List loop
                  Append (Node, Item);
                  Append (Item, Node);
               end loop;
            else
               Ada.Text_IO.Put_Line ("Bad line: " & Line (1 .. Last));
               return;
            end if;
         end;
      end loop;
   end Load;

   type Node_Distance is range 0 .. 9999;
   Unknown : constant Node_Distance := Node_Distance'Last;

   type Distance_Array is array (Node_Id) of Node_Distance;

   procedure Fill_Distance
     (Map    : Link_List_Array;
      Dist   : out Distance_Array;
      Origin : Node_Id)
   is
      Changed : Boolean;
   begin
      Dist := [others => Unknown];
      Dist (Origin) := 0;

      for J in Node_Distance loop
         Changed := False;

         for Item in Dist'Range when Dist (Item) = J loop
            for Next of Map (Item).List when Dist (Next) = Unknown loop
               Dist (Next) := J + 1;
               Changed := True;
            end loop;
         end loop;

         exit when not Changed;
      end loop;
   end Fill_Distance;

   type Position is record
      X, Y : Node_Distance;
   end record;

   type Position_Array is array (Node_Id range 1 .. 3) of Position;

   procedure Solve
     (Dist   : Distance_Array;
      Known  : Position_Array;
      Result : out Position)
   is
      function Distance (Left, Right : Position) return Node_Distance is
        (abs (Left.X - Right.X) + abs (Left.Y - Right.Y));

      Min : constant Node_Distance :=
        Node_Distance'Min (Node_Distance'Min (Dist (1), Dist (2)), Dist (3));
      Index : constant Node_Id :=
        (if Dist (1) = Min then 1 elsif Dist (2) = Min then 2 else 3);
   begin
      for X in Known (Index).X - Min .. Known (Index).X + Min loop
         for Y in Known (Index).Y - Min .. Known (Index).Y + Min loop
            if (for all J in Known'Range =>
                  Dist (J) = Distance ((X, Y), Known (J)))
            then
               Result := (X, Y);
               Ada.Text_IO.Put_Line (Result'Image);
            end if;
         end loop;
      end loop;
   end Solve;

   procedure Find_Corner (Map : Link_List_Array; Node : out Node_Id) is
   begin
      for J in Map'Range when Map (J).Length = 2 loop
         Node := J;
         return;
      end loop;

      raise Constraint_Error;
   end Find_Corner;

   Dist_1   : Distance_Array;
   Dist_2   : Distance_Array;
   Corner_1 : Node_Id;
   Corner_2 : Node_Id;
   Map      : Link_List_Array := [others => (Length => 0, List => [])];
begin
   Load (Map);
   Find_Corner (Map, Corner_1);
   Fill_Distance (Map, Dist_1, Origin => Corner_1);

   for J in Dist_1'Range when Dist_1 (J) = 40 and Map (J).Length = 2 loop
      Corner_2 := J;
      exit;
   end loop;

   Fill_Distance (Map, Dist_2, Origin => Corner_2);

   declare
      X1, Y1 : Node_Distance'Base;
   begin
      for J in Node_Id when J in 1 .. 3 | 2026 loop
         declare
            Y : constant Node_Distance'Base :=
              (Dist_1 (J) + Dist_2 (J) - 40) / 2;

            X : constant Node_Distance'Base := Dist_1 (J) - Y;
         begin
            if J = 1 then
               X1 := X;
               Y1 := Y;
            end if;
            Ada.Text_IO.Put (X'Image & Y'Image);
            Ada.Text_IO.Put (" => ");
            Ada.Text_IO.Put (Node_Distance'Image (X - X1 + 47));
            Ada.Text_IO.Put (Node_Distance'Image (Y - Y1 + 30));
            Ada.Text_IO.New_Line;
         end;
      end loop;
   end;

   declare
      Dist   : Distance_Array;
      Ignore : Position;
   begin
      Ada.Text_IO.Put_Line ("My first aproach:");
      Fill_Distance (Map, Dist, Origin => 2026);
      Solve (Dist, [(47, 30), (29, 59), (56, 35)], Ignore);
   end;
end Advent.Day_06;
