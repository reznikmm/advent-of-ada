with Ada.Text_IO;

procedure Advent.Day_05 with SPARK_Mode is
   type Button_Kind is (Mult, Div, Backspace, Digit, Replace, Oct);

   subtype One_Digit is Natural range 0 .. 9;
   subtype Display_Output is Natural range 0 .. 9999;

   type Button (Kind : Button_Kind := Button_Kind'First) is record
      case Kind is
         when Mult | Div | Digit =>
            Value : One_Digit;
         when Replace =>
            From, To : One_Digit;
         when others =>
            null;
      end case;
   end record;

   --  Octal digits of Value read as a decimal number (9999 = 8#23417#)
   function Oct (Value : Display_Output) return Natural is
     (Value mod 8
      + Value / 8#10# mod 8 * 10
      + Value / 8#100# mod 8 * 100
      + Value / 8#1000# mod 8 * 1_000
      + Value / 8#10000# * 10_000);

   function Replace_Digit (Value, From, To : One_Digit) return One_Digit is
     (if Value = From then To else Value);

   --  Replace each significant decimal digit From of Value by To
   function Replace
     (Value : Display_Output; From, To : One_Digit) return Display_Output is
       (Replace_Digit (Value mod 10, From, To)
        + (if Value >= 10
           then 10 * Replace_Digit (Value / 10 mod 10, From, To) else 0)
        + (if Value >= 100
           then 100 * Replace_Digit (Value / 100 mod 10, From, To) else 0)
        + (if Value >= 1000
           then 1000 * Replace_Digit (Value / 1000, From, To) else 0));

   function Real_Apply
     (Value : Display_Output; Next : Button) return Natural is
       (case Next.Kind is
          when Mult => Value * Next.Value,
          when Div =>
            (if Next.Value = 0 then Value else Value / Next.Value),
          when Digit => Value * 10 + Next.Value,
          when Backspace => Value / 10,
          when Replace => Replace (Value, Next.From, Next.To),
          when Oct => Oct (Value));

   function Apply
     (Value : Display_Output; Next : Button) return Display_Output is
       (declare
          Result : constant Natural := Real_Apply (Value, Next);
        begin
          (if Result > 9999 then Value else Result));

   procedure Parse_Button
     (Text   : String;
      Index  : in out Positive;
      Result : out Button;
      Ok     : out Boolean)
   with
     Pre  =>
       Text'Last < Positive'Last
       and then Index <= Text'Last + 1
       and then not Result'Constrained,
     Post => Index <= Text'Last + 1;

   procedure Parse_Button
     (Text   : String;
      Index  : in out Positive;
      Result : out Button;
      Ok     : out Boolean)
   is
      function Peek return Character is
        (if Index in Text'Range then Text (Index) else ASCII.NUL);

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

      procedure Expect_Digit (Value : out One_Digit) is
         Char : constant Character := Peek;
      begin
         if Char in '0' .. '9' then
            Value := Character'Pos (Char) - Character'Pos ('0');
            Expect (Char);
         else
            Value := 0;
            Ok := False;
         end if;
      end Expect_Digit;

      Value : One_Digit;
   begin
      Result := (Kind => Backspace);
      Ok := Index <= Text'Last;

      if not Ok then
         return;
      elsif Peek = ' ' then
         Expect (' ');
      end if;

      Expect ('[');

      case Peek is
         when '*' =>
            Expect ('*');
            Expect_Digit (Value);
            Result := (Kind => Mult, Value => Value);
         when '/' =>
            Expect ('/');
            Expect_Digit (Value);
            Result := (Kind => Div, Value => Value);
         when 'b' =>
            Expect ("bksp");
         when 'o' =>
            Result := (Kind => Oct);
            Expect ("oct");
         when '0' .. '9' =>
            Expect_Digit (Value);

            if Peek = '-' then
               Expect ("->");
               Result := (Replace, From => Value, To => 0);
               Expect_Digit (Result.To);
            else
               Result := (Kind => Digit, Value => Value);
            end if;
         when others =>
            Ok := False;
      end case;

      Expect (']');
   end Parse_Button;

   Buttons : array (1 .. 10) of Button := [others => (Kind => Backspace)];
   Count   : Natural range 0 .. Buttons'Last := 0;
   Found   : array (Display_Output) of Boolean := [0 => True, others => False];
   Changed : Boolean := True;
   Result  : Natural := 0;
begin
   declare
      Line  : String (1 .. 200) with Relaxed_Initialization;
      Last  : Natural range 0 .. 200;
      Index : Positive := 1;
      Ok    : Boolean;
   begin
      begin
         Ada.Text_IO.Get_Line (Line, Last);
      exception
         when Ada.Text_IO.End_Error =>
            return;
      end;

      for J in Buttons'Range loop
         pragma Loop_Invariant (Count = J - 1 and Index <= Last + 1);

         Parse_Button
           (Line (1 .. Last),
            Index  => Index,
            Result => Buttons (J),
            Ok     => Ok);

         exit when not Ok;

         Count := @ + 1;
      end loop;
   end;

   --  Mark every display value reachable from 0, until nothing changes
   while Changed loop
      Changed := False;

      for Value in Display_Output when Found (Value) loop
         for B of Buttons (1 .. Count) loop
            declare
               Variant : constant Display_Output := Apply (Value, B);
            begin
               if not Found (Variant) then
                  Found (Variant) := True;
                  Changed := True;
               end if;
            end;
         end loop;
      end loop;
   end loop;

   for Value in Display_Output when Found (Value) loop
      pragma Loop_Invariant (Result <= Value * 9999);
      Result := @ + Value;
   end loop;

   Ada.Text_IO.Put_Line (Result'Image);
end Advent.Day_05;
