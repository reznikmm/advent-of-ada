--  My solution before I ask Claude to rewrite it for SPARK.
--  It requires 64Mb of stack to work: `ulimit -s $((64*1024))`

with Ada.Numerics.Long_Long_Real_Arrays;
with Ada.Strings.Hash;
with Ada.Integer_Text_IO;
with Ada.Text_IO;

with SPARK.Containers.Formal.Vectors;
with SPARK.Containers.Formal.Hashed_Maps;

procedure Advent.Day_07 with SPARK_Mode is

   subtype Location_Name is String (1 .. 6);

   Empty_Name : constant Location_Name := "      ";
   --  Shovel     : constant Location_Name := "SHOVEL";

   type Location_Kind is (Position, Step, Between);

   type Location (Kind : Location_Kind := Step) is record
      case Kind is
         when Position =>
            X, Y : Positive;
         when Step =>
            From : Location_Name;
            DX, DY : Integer;
         when Between =>
            Left, Right : Location_Name;
      end case;
   end record;

   package Index_Maps is new SPARK.Containers.Formal.Hashed_Maps
     (Key_Type     => Location_Name,
      Element_Type => Positive,
      Hash         => Ada.Strings.Hash);

   type Location_Info is record
      Name  : Location_Name;
      Value : Location;
   end record;

   package Location_Vectors is new SPARK.Containers.Formal.Vectors
     (Positive, Location_Info);

   procedure Swap (Left, Right : in out Location_Name) is
      Copy : constant Location_Name := Left;
   begin
      Left := Right;
      Right := Copy;
   end Swap;

   procedure Parse_Line
     (Text   : String;
      Name   : out Location_Name;
      Result : out Location;
      Ok     : out Boolean)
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

      procedure Expect (Next : String)
        with Pre  => Text'Last < Positive'Last and then Index <= Text'Last + 1,
             Post => Index <= Text'Last + 1
      is
      begin
         for Item of Next loop
            pragma Loop_Invariant (Index <= Text'Last + 1);
            Expect (Item);
         end loop;
      end Expect;

      procedure Expect_Name (Value : out Location_Name) is
         Char : Character := Peek;
      begin
         Value := Empty_Name;
         for Item of Value loop
            exit when Char not in 'A' .. 'Z';
            Item := Char;
            Expect (Char);
            Char := Peek;
         end loop;
      end Expect_Name;

      procedure Expect_Cordinate (Result : out Integer) is
         Invert : constant Boolean := Peek = '-';
         Char   : Character;
         Count  : Natural := 0;
      begin
         Result := 0;

         if Invert then
            Expect ('-');
         elsif Peek = '+' then
            Expect ('+');
         end if;

         Char := Peek;

         while Char in '0' .. '9' loop
            Result := 10 * Result + Character'Pos (Char) - Character'Pos ('0');
            Expect (Char);
            Char := Peek;
            Count := Count + 1;
         end loop;

         if Count = 0 then
            Ok := False;
         elsif Invert then
            Result := -Result;
         end if;
      end Expect_Cordinate;

   begin
      Ok := True;
      Expect_Name (Name);
      Expect (" is ");

      case Peek is
         when 'a' =>
            Result := (Kind => Position, X => 1, Y => 1);
            Expect ("at ");
            Expect_Cordinate (Result.X);
            Expect (',');
            Expect_Cordinate (Result.Y);
         when 'b' =>
            Result := (Kind => Between, Left | Right => Empty_Name);
            Expect ("between ");
            Expect_Name (Result.Left);
            Expect (" and ");
            Expect_Name (Result.Right);

            if Result.Left > Result.Right then
               Swap (Result.Left, Result.Right);
            end if;
         when others =>
            Result := (Kind => Step, others => <>);
            Expect_Cordinate (Result.DX);
            Expect (',');
            Expect_Cordinate (Result.DY);
            Expect (" from ");
            Expect_Name (Result.From);
      end case;
   end Parse_Line;

   Found : Index_Maps.Map (1000, Index_Maps.Default_Modulus (1000));
   List  : Location_Vectors.Vector (1000);

   procedure Append (Name : Location_Name) is
   begin
      if Index_Maps.Contains (Found, Name) then
         return;
      else
         Index_Maps.Insert
           (Found, Name, Natural (Index_Maps.Length (Found)) + 1);
      end if;
   end Append;

   function Index (Name : Location_Name) return Positive is
     (Index_Maps.Element (Found, Name));

   function Solve
     (M : Ada.Numerics.Long_Long_Real_Arrays.Real_Matrix;
      V : Ada.Numerics.Long_Long_Real_Arrays.Real_Vector)
      return Ada.Numerics.Long_Long_Real_Arrays.Real_Vector
   is
      use Ada.Numerics.Long_Long_Real_Arrays;

      ATA : Real_Matrix := Transpose (M) * M;
      ATB : constant Real_Vector := Transpose (M) * V;
   begin
      for J in ATA'First (1) .. ATA'Last (1) loop
         ATA (J, J) := @ + 1.0E-12;
      end loop;

      return Ada.Numerics.Long_Long_Real_Arrays.Solve (ATA, ATB);
   end Solve;
begin
   while not Ada.Text_IO.End_Of_File loop
      declare
         Line  : String (1 .. 40) with Relaxed_Initialization;
         Last  : Natural range 0 .. 40;
         Name  : Location_Name;
         Value : Location;
         Ok    : Boolean;
      begin
         begin
            Ada.Text_IO.Get_Line (Line, Last);
         exception
            when Ada.Text_IO.End_Error =>
               return;
         end;

         Parse_Line (Line (1 .. Last), Name, Value, Ok);

         if Ok then
            Location_Vectors.Append (List, (Name, Value));
         else
            Ada.Text_IO.Put_Line ("Bad line: " & Line (1 .. Last));
            return;
         end if;
      end;
   end loop;

   for Item of List loop
      Append (Item.Name);
      case Item.Value.Kind is
         when Position =>
            null;
         when Step =>
            Append (Item.Value.From);
         when Between =>
            Append (Item.Value.Left);
            Append (Item.Value.Right);
      end case;
   end loop;

   declare
      Size : constant Positive := Positive (Index_Maps.Length (Found));
      Last : Natural := 0;
      M    : Ada.Numerics.Long_Long_Real_Arrays.Real_Matrix
        (1 .. Size, 1 .. Size) := [others => [others => 0.0]];

      X    : Ada.Numerics.Long_Long_Real_Arrays.Real_Vector (1 .. Size) :=
        [others => 0.0];

      Y    : Ada.Numerics.Long_Long_Real_Arrays.Real_Vector (1 .. Size) :=
        [others => 0.0];
   begin
      for Item of List loop
         case Item.Value.Kind is
            when Position =>
               Last := @ + 1;
               M (Last, Index (Item.Name)) := 1.0;
               X (Last) := Long_Long_Float (Item.Value.X);
               Y (Last) := Long_Long_Float (Item.Value.Y);
            when Step =>
               Last := @ + 1;
               M (Last, Index (Item.Name)) := 1.0;
               M (Last, Index (Item.Value.From)) := -1.0;
               X (Last) := Long_Long_Float (Item.Value.DX);
               Y (Last) := Long_Long_Float (Item.Value.DY);
         when Between =>
               Last := @ + 1;
               M (Last, Index (Item.Name)) := 1.0;
               M (Last, Index (Item.Value.Left)) := -0.5;
               M (Last, Index (Item.Value.Right)) := -0.5;
               X (Last) := 0.0;
               Y (Last) := 0.0;
         end case;
      end loop;

      Ada.Text_IO.Put_Line (Last'Image);

      X := Solve
        ([for J in 1 .. Last => [for K in 1 .. Size => M (J, K)]],
         X (1 .. Last));

      Y := Solve
        ([for J in 1 .. Last => [for K in 1 .. Size => M (J, K)]],
         Y (1 .. Last));

      Ada.Text_IO.Put (X (Index ("X     "))'Image);
      Ada.Text_IO.Put_Line (Y (Index ("X     "))'Image);

      Ada.Integer_Text_IO.Put (Integer (X (Index ("X     "))));
      Ada.Integer_Text_IO.Put (Integer (Y (Index ("X     "))));
   end;

end Advent.Day_07;
