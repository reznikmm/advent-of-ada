--  SPARK version was made by Claude. See *_origin.adb for initial version.

with Ada.Containers;
with Ada.Text_IO;

with SPARK.Containers.Formal.Vectors;
with SPARK.Containers.Formal.Hashed_Maps;

procedure Advent.Day_07 with SPARK_Mode is

   use type Ada.Containers.Count_Type;

   subtype Location_Name is String (1 .. 6);

   Empty_Name : constant Location_Name := "      ";
   Target     : constant Location_Name := "X     ";

   type Location_Kind is (Position, Step, Between);

   type Location (Kind : Location_Kind := Step) is record
      case Kind is
         when Position =>
            X, Y : Integer;
         when Step =>
            From : Location_Name;
            DX, DY : Integer;
         when Between =>
            Left, Right : Location_Name;
      end case;
   end record;

   use type Ada.Containers.Hash_Type;

   function Code (Char : Character) return Ada.Containers.Hash_Type is
     (Character'Pos (Char));

   function Hash (Name : Location_Name) return Ada.Containers.Hash_Type is
     (((((Code (Name (1)) * 31 + Code (Name (2))) * 31
          + Code (Name (3))) * 31 + Code (Name (4))) * 31
          + Code (Name (5))) * 31 + Code (Name (6)));
   --  An expression function, so the proof sees that equal names have
   --  equal hashes.

   Max_Lines : constant := 1000;
   Max_Names : constant := 3 * Max_Lines;
   --  Each line names at most three locations

   package Index_Maps is new SPARK.Containers.Formal.Hashed_Maps
     (Key_Type     => Location_Name,
      Element_Type => Positive,
      Hash         => Hash);

   type Location_Info is record
      Name  : Location_Name;
      Value : Location;
   end record;

   package Location_Vectors is new SPARK.Containers.Formal.Vectors
     (Positive, Location_Info);

   ---------------------
   -- Modular algebra --
   ---------------------

   --  The linear system is solved exactly in the field of integers modulo
   --  the prime 2**31 - 1. The answer is an integer much smaller than P,
   --  so it is recovered from its residue.

   P : constant := 2_147_483_647;

   subtype Residue is Natural range 0 .. P - 1;

   function Add (Left, Right : Residue) return Residue is
     (Residue ((Long_Long_Integer (Left) + Long_Long_Integer (Right)) mod P));

   function Sub (Left, Right : Residue) return Residue is
     (Residue ((Long_Long_Integer (Left) - Long_Long_Integer (Right)) mod P));

   function Mul (Left, Right : Residue) return Residue is
     (Residue ((Long_Long_Integer (Left) * Long_Long_Integer (Right)) mod P));

   function To_Residue (Value : Integer) return Residue is
     (Residue (Long_Long_Integer (Value) mod P));

   function To_Integer (Value : Residue) return Integer is
     (if Value > P / 2 then Value - P else Value);
   --  Map a residue to the symmetric range -P/2 .. P/2

   function Inverse (Value : Residue) return Residue;
   --  Value ** (P - 2), that is 1 / Value when Value /= 0 (Fermat)

   function Inverse (Value : Residue) return Residue is
      Result : Residue := 1;
      Base   : Residue := Value;
      Power  : Natural := P - 2;
   begin
      while Power > 0 loop
         pragma Loop_Variant (Decreases => Power);

         if Power mod 2 = 1 then
            Result := Mul (Result, Base);
         end if;

         Base := Mul (Base, Base);
         Power := Power / 2;
      end loop;

      return Result;
   end Inverse;

   type Matrix is array (Positive range <>, Positive range <>) of Residue;

   type Pivot_Map is array (Positive range <>) of Natural;

   procedure Eliminate (M : in out Matrix; Pivot_Row : out Pivot_Map)
     with Pre  => M'First (1) = 1
                    and then M'Last (1) >= 1
                    and then M'First (2) = 1
                    and then M'Last (2) >= 1
                    and then Pivot_Row'First = 1
                    and then Pivot_Row'Last <= M'Last (2),
          Post => (for all C in Pivot_Row'Range =>
                     Pivot_Row (C) <= M'Last (1));
   --  Reduce M to the reduced row echelon form in its first
   --  Pivot_Row'Length columns; the other columns are right-hand sides.
   --  Pivot_Row (C) is the row of the pivot of column C, or 0 if C has no
   --  pivot (the unknown C is free).

   procedure Eliminate (M : in out Matrix; Pivot_Row : out Pivot_Map) is
      Rows : constant Natural := M'Last (1);
      Last : constant Natural := M'Last (2);
      Row  : Natural := 0;  --  Pivot rows found so far
   begin
      Pivot_Row := [others => 0];

      for Col in Pivot_Row'Range loop
         pragma Loop_Invariant (Row <= Rows);
         pragma Loop_Invariant
           (for all C in Pivot_Row'Range => Pivot_Row (C) <= Row);

         exit when Row = Rows;

         declare
            Found : Natural := 0;
         begin
            for R in Row + 1 .. Rows loop
               if M (R, Col) /= 0 then
                  Found := R;
                  exit;
               end if;
            end loop;

            if Found /= 0 then
               Row := Row + 1;

               if Found /= Row then
                  for C in 1 .. Last loop
                     declare
                        Copy : constant Residue := M (Row, C);
                     begin
                        M (Row, C) := M (Found, C);
                        M (Found, C) := Copy;
                     end;
                  end loop;
               end if;

               declare
                  Factor : constant Residue := Inverse (M (Row, Col));
               begin
                  for C in Col .. Last loop
                     M (Row, C) := Mul (M (Row, C), Factor);
                  end loop;
               end;

               for R in 1 .. Rows loop
                  if R /= Row and then M (R, Col) /= 0 then
                     declare
                        Factor : constant Residue := M (R, Col);
                     begin
                        for C in Col .. Last loop
                           M (R, C) :=
                             Sub (M (R, C), Mul (Factor, M (Row, C)));
                        end loop;
                     end;
                  end if;
               end loop;

               Pivot_Row (Col) := Row;
            end if;
         end;
      end loop;
   end Eliminate;

   -------------
   -- Parsing --
   -------------

   procedure Swap (Left, Right : in out Location_Name);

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
     with Pre => not Result'Constrained
                   and then Text'First >= 1
                   and then Text'Last < Positive'Last;

   procedure Parse_Line
     (Text   : String;
      Name   : out Location_Name;
      Result : out Location;
      Ok     : out Boolean)
   is
      Index : Positive := Text'First;

      function Peek return Character is
        (if Index in Text'Range then Text (Index) else ' ');

      procedure Expect (Next : Character)
        with Pre => Text'Last < Positive'Last
      is
      begin
         if Ok and then Index in Text'Range and then Text (Index) = Next then
            Index := @ + 1;
         else
            Ok := False;
         end if;
      end Expect;

      procedure Expect (Next : String)
        with Pre => Text'Last < Positive'Last
      is
      begin
         for Item of Next loop
            Expect (Item);
         end loop;
      end Expect;

      procedure Expect_Name (Value : out Location_Name)
        with Pre => Text'Last < Positive'Last
      is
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
         Invert    : constant Boolean := Peek = '-';
         Char      : Character;
         Has_Digit : Boolean := False;
      begin
         Result := 0;

         if Invert then
            Expect ('-');
         elsif Peek = '+' then
            Expect ('+');
         end if;

         Char := Peek;

         while Char in '0' .. '9' loop
            pragma Loop_Invariant (Result in 0 .. 999_999_999);
            exit when Result >= 100_000_000;  --  Too long, rejected below

            Result := 10 * Result + Character'Pos (Char) - Character'Pos ('0');
            Expect (Char);
            Char := Peek;
            Has_Digit := True;
         end loop;

         if not Has_Digit then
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
            Result := (Kind => Position, X | Y => 0);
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
            Result := (Kind => Step, From => Empty_Name, DX | DY => 0);
            Expect_Cordinate (Result.DX);
            Expect (',');
            Expect_Cordinate (Result.DY);
            Expect (" from ");
            Expect_Name (Result.From);
      end case;

      Ok := Ok and then Index = Text'Last + 1;
   end Parse_Line;

   -------------------------
   -- Naming the unknowns --
   -------------------------

   Found : Index_Maps.Map (Max_Names, Index_Maps.Default_Modulus (Max_Names));
   List  : Location_Vectors.Vector (Max_Lines);

   function Valid_Indexes return Boolean is
     (for all Name of Found =>
        Index_Maps.Element (Found, Name)
          in 1 .. Integer (Index_Maps.Length (Found)))
     with Ghost;
   --  Every name has an index in 1 .. Length (Found)

   procedure Append (Name : Location_Name; Index : out Positive)
     with Pre  => Valid_Indexes
                    and then Index_Maps.Length (Found) < Found.Capacity,
          Post => Valid_Indexes
                    and Index_Maps.Length (Found) in
                      Index_Maps.Length (Found)'Old
                        .. Index_Maps.Length (Found)'Old + 1
                    and Index in 1 .. Integer (Index_Maps.Length (Found));
   --  Return the index of Name, giving it the next index if it is new

   procedure Append (Name : Location_Name; Index : out Positive) is
   begin
      if Index_Maps.Contains (Found, Name) then
         Index := Index_Maps.Element (Found, Name);
      else
         Index := Natural (Index_Maps.Length (Found)) + 1;
         Index_Maps.Insert (Found, Name, Index);
      end if;
   end Append;

   type Equation is record
      Kind       : Location_Kind;
      Self, A, B : Positive;  --  Indexes of the unknowns
      DX, DY     : Integer;   --  Right-hand sides
   end record;

   type Equation_Array is array (1 .. Max_Lines) of Equation;

   Equations : Equation_Array := [others => (Position, 1, 1, 1, 0, 0)];
   Count     : Natural;
begin
   while not Ada.Text_IO.End_Of_File loop
      pragma Loop_Invariant (Location_Vectors.Length (List) <= Max_Lines);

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
               exit;
         end;

         Parse_Line (Line (1 .. Last), Name, Value, Ok);

         if not Ok then
            Ada.Text_IO.Put_Line ("Bad line: " & Line (1 .. Last));
            return;
         elsif Location_Vectors.Length (List) = List.Capacity then
            Ada.Text_IO.Put_Line ("Too many lines");
            return;
         end if;

         Location_Vectors.Append (List, (Name, Value));
      end;
   end loop;

   Count := Natural (Location_Vectors.Length (List));

   if Count = 0 then
      Ada.Text_IO.Put_Line ("No input");
      return;
   end if;

   for J in 1 .. Count loop
      pragma Loop_Invariant (Valid_Indexes);
      pragma Loop_Invariant
        (Index_Maps.Length (Found) <= 3 * Ada.Containers.Count_Type (J - 1));
      pragma Loop_Invariant
        (for all K in 1 .. J - 1 =>
           Equations (K).Self <= Integer (Index_Maps.Length (Found))
           and Equations (K).A <= Integer (Index_Maps.Length (Found))
           and Equations (K).B <= Integer (Index_Maps.Length (Found)));

      declare
         Item : constant Location_Info := Location_Vectors.Element (List, J);
         Self : Positive;
      begin
         Append (Item.Name, Self);

         case Item.Value.Kind is
            when Position =>
               Equations (J) :=
                 (Position, Self, Self, Self, Item.Value.X, Item.Value.Y);
            when Step =>
               declare
                  From : Positive;
               begin
                  Append (Item.Value.From, From);
                  Equations (J) :=
                    (Step, Self, From, From, Item.Value.DX, Item.Value.DY);
               end;
            when Between =>
               declare
                  Left, Right : Positive;
               begin
                  Append (Item.Value.Left, Left);
                  Append (Item.Value.Right, Right);
                  Equations (J) := (Between, Self, Left, Right, 0, 0);
               end;
         end case;
      end;
   end loop;

   if not Index_Maps.Contains (Found, Target) then
      Ada.Text_IO.Put_Line ("No X location");
      return;
   end if;

   declare
      Rows : constant Positive := Count;
      Size : constant Positive := Positive (Index_Maps.Length (Found));
      X_Column : constant Positive := Size + 1;
      Y_Column : constant Positive := Size + 2;

      Target_Index : constant Positive := Index_Maps.Element (Found, Target);

      M : Matrix (1 .. Rows, 1 .. Y_Column) := [others => [others => 0]];
      Pivot_Row : Pivot_Map (1 .. Size);
      Row       : Natural;
   begin
      --  One row per equation, unknowns in columns 1 .. Size:
      --    Self = (X, Y)                  =>  Self       = (X, Y)
      --    Self = A + (DX, DY)            =>  Self - A   = (DX, DY)
      --    Self = (A + B) / 2             =>  2 Self - A - B = 0

      for J in 1 .. Count loop
         declare
            Item : constant Equation := Equations (J);
         begin
            case Item.Kind is
               when Position =>
                  M (J, Item.Self) := Add (M (J, Item.Self), 1);
               when Step =>
                  M (J, Item.Self) := Add (M (J, Item.Self), 1);
                  M (J, Item.A) := Sub (M (J, Item.A), 1);
               when Between =>
                  M (J, Item.Self) := Add (M (J, Item.Self), 2);
                  M (J, Item.A) := Sub (M (J, Item.A), 1);
                  M (J, Item.B) := Sub (M (J, Item.B), 1);
            end case;

            M (J, X_Column) := To_Residue (Item.DX);
            M (J, Y_Column) := To_Residue (Item.DY);
         end;
      end loop;

      Eliminate (M, Pivot_Row);

      --  The system is inconsistent if a zero row has a nonzero right side

      for R in 1 .. Rows loop
         if (for all C in 1 .. Size => M (R, C) = 0)
           and then (M (R, X_Column) /= 0 or M (R, Y_Column) /= 0)
         then
            Ada.Text_IO.Put_Line ("Inconsistent system");
            return;
         end if;
      end loop;

      --  X is determined if its column has a pivot and its pivot row does
      --  not depend on any free unknown.

      Row := Pivot_Row (Target_Index);

      if Row = 0
        or else (for some C in 1 .. Size =>
                   Pivot_Row (C) = 0 and then M (Row, C) /= 0)
      then
         Ada.Text_IO.Put_Line ("X is not determined");
         return;
      end if;

      Ada.Text_IO.Put_Line
        (To_Integer (M (Row, X_Column))'Image
         & To_Integer (M (Row, Y_Column))'Image);
   end;
end Advent.Day_07;
