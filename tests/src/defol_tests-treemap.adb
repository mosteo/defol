pragma Alire_Test;

with Ada.Strings.Fixed;

with AnsiAda;

with Defol_Treemap; use Defol_Treemap;

with GNAT.IO;

with Umwi;

procedure Defol_Tests.Treemap is

   LF : constant Character := ASCII.LF;

   --------------
   -- Contains --
   --------------

   function Contains (Text, Pattern : String) return Boolean
   is (Ada.Strings.Fixed.Index (Text, Pattern) > 0);

   ------------
   -- Render --
   ------------

   function Render (Root          : Folder_Ptr;
                    Width, Height : Positive;
                    Mode          : Modes := Plain;
                    Align_To      : Folder_Ptr := null) return String
   is
      --  Also checks that all lines have the exact width
      Map : Canvas (Width, Height, Mode);

      function Lines (Row : Positive) return String
      is (Line (Map, Row) & LF
          & (if Row < Height then Lines (Row + 1) else ""));
   begin
      Draw (Map, Root, 1, 1, Width, Height, Align_To);

      for Row in 1 .. Height loop
         declare
            Text : constant String := AnsiAda.Scrub (Line (Map, Row));
            Used : constant Natural :=
                     Umwi.Count (Umwi.UTF8_String (Text)).Width;
         begin
            Assert (Used = Width,
                    "Expected width" & Width'Image & " but got" & Used'Image
                    & " in: " & Text);
            Assert (Mode /= Plain
                    or else (for all Char of Text => Char in ' ' .. '~'),
                    "Not plain: " & Text);
            Assert (Mode = ANSI
                    or else not Contains (Line (Map, Row), "" & ASCII.ESC));
         end;
      end loop;

      return Lines (1);
   end Render;

   ------------------
   -- Assert_Equal --
   ------------------

   procedure Assert_Equal (Actual, Expected : String) is
   begin
      if Actual /= Expected then
         GNAT.IO.Put_Line ("Expected:" & LF & Expected);
         GNAT.IO.Put_Line ("Actual:" & LF & Actual);
         raise Program_Error with "Unexpected output";
      end if;
   end Assert_Equal;

   -----------------
   -- Exact_Output --
   -----------------

   procedure Exact_Output is
      Root   : constant Folder_Ptr := New_Folder ("root");
      Y2021  : constant Folder_Ptr := New_Folder ("2021", Root);
      Y2019  : constant Folder_Ptr := New_Folder ("2019", Root);
      Backup : constant Folder_Ptr := New_Folder ("backup", Root);
   begin
      Add_File (Y2021, 90, Unmatched);
      Add_File (Y2021, 60, Kept);
      Add_File (Y2021, 60, Unmatched);
      Add_File (Y2019, 200, Kept);
      Add_File (Backup, 190, Doomed);
      Add_File (Backup, 0, Doomed); --  Not drawn, as it is empty

      Assert_Equal
        (Render (Root, 45, 4),
         "+2021----------++=2019=-------++#backup#----+" & LF &
         "|............==||=============||############|" & LF &
         "|======........||=============||############|" & LF &
         "+--------------++-------------++------------+" & LF);
      Assert_Equal
        (Render (Root, 45, 4, UTF8),
         U ("┌2021──────────┐┌░2019░───────┐┌█backup█────┐") & LF &
         U ("│············░░││░░░░░░░░░░░░░││████████████│") & LF &
         U ("│░░░░░░········││░░░░░░░░░░░░░││████████████│") & LF &
         U ("└──────────────┘└─────────────┘└────────────┘") & LF);

      --  Colors are the only difference in the fills
      Assert_Equal (AnsiAda.Scrub (Sample (Unmatched, ANSI)), U ("·"));
      for Status in Statuses loop
         Assert_Equal (AnsiAda.Scrub (Sample (Status, ANSI)),
                       Sample (Status, UTF8));
         Assert (Contains (Sample (Status, ANSI), "" & ASCII.ESC));
      end loop;

      Assert (Size (Root) = 600);
      Assert (Usage (Root) = (Unmatched => (150, 2),
                              Kept      => (260, 2),
                              Linked    => (0, 0),
                              Doomed    => (190, 2)));
      Assert (Total (Root) = (600, 6));
      Assert (Skipped (Root) = (0, 0));
      Assert (not Fully_Matched (Root));
      Assert (Fully_Matched (Y2019) and then not Fully_Doomed (Y2019));
      Assert (Fully_Doomed (Backup));

      --  Anything unmatched spoils the folder, even if it has no data, but not
      --  its siblings.
      Add_File (Backup, 0, Unmatched, Skipped => True);
      Assert (Skipped (Root) = (0, 1));
      Assert (Usage (Root) (Unmatched) = (150, 3));
      Assert (not Fully_Matched (Backup));
      Assert (Contains (Render (Root, 45, 4), "+backup-"));
      Assert (Contains (Render (Root, 45, 4), "+=2019=-"));
   end Exact_Output;

   -------------
   -- Nesting --
   -------------

   procedure Nesting is
      Root  : constant Folder_Ptr := New_Folder ("root");
      Outer : constant Folder_Ptr := New_Folder ("outer", Root);
      Inner : constant Folder_Ptr := New_Folder ("inner", Outer);
      One   : constant Folder_Ptr := New_Folder ("one", Inner);
      Two   : constant Folder_Ptr := New_Folder ("two", Inner);
   begin
      Assert (Contains (Render (Root, 40, 12), "(no data)"));
      Assert (not Fully_Matched (Root));

      Add_File (One, 100, Kept);
      Add_File (Two, 100, Doomed);
      Add_File (Inner, 100, Doomed);

      declare
         Text : constant String := Render (Root, 60, 16);
      begin
         Assert (Contains (Text, "=outer/inner="));
         Assert (Contains (Text, "=one="));
         Assert (Contains (Text, "#two#"));
         Assert (Contains (Text, "(files)"));
      end;

      --  Links in the outer folder don't affect the inner one
      Add_File (Outer, 0, Unmatched, Skipped => True);
      declare
         Text : constant String := Render (Root, 60, 16);
      begin
         Assert (Contains (Text, "+outer-"));
         Assert (Contains (Text, "=inner="));
      end;
   end Nesting;

   ----------------
   -- Small_Data --
   ----------------

   procedure Small_Data is
      --  Tiny amounts must be visible
      Root : constant Folder_Ptr := New_Folder ("root");
   begin
      Add_File (Root, 10 ** 15, Unmatched);
      Add_File (Root, 1, Doomed);
      Add_File (Root, 10 ** 15, Unmatched);
      Add_File (Root, 1, Kept);
      Assert (Contains (Render (Root, 60, 16), "#"));
      Assert (Contains (Render (Root, 60, 16), "="));
   end Small_Data;

   -----------
   -- Links --
   -----------

   procedure Links is
      Root : constant Folder_Ptr := New_Folder ("root");
      Dir  : constant Folder_Ptr := New_Folder ("dir", Root);
   begin
      --  They are also deleted, so they don't prevent the mark
      Add_File (Dir, 50, Linked);
      Add_File (Dir, 50, Doomed);
      Assert (Fully_Doomed (Dir));
      Assert (Total (Dir) = (100, 2));
      Assert_Equal (Render (Root, 12, 3),
                    "+#dir#-----+" & LF &
                    "|%%%%%#####|" & LF &
                    "+----------+" & LF);
      Assert (Contains (Render (Root, 12, 3, UTF8), U ("│▓▓▓▓▓█████│")));
      for Status in Statuses loop
         Assert (not Contains (Sample (Status, UTF8), "" & ASCII.ESC));
      end loop;
   end Links;

   ---------------
   -- Alignment --
   ---------------

   procedure Alignment is

      function Tree (Y2019, Y2020, Y2021, Music, Docs, Old : Bytes)
                     return Folder_Ptr
      is
         --  Folders without data don't get a box
         Root : constant Folder_Ptr := New_Folder ("root");

         procedure Add (Name : String; Size : Bytes) is
         begin
            Add_File (New_Folder (Name, Root), Size, Unmatched);
         end Add;
      begin
         Add ("2019", Y2019);
         Add ("2020", Y2020);
         Add ("2021", Y2021);
         Add ("music", Music);
         Add ("docs", Docs);
         Add ("old", Old);
         return Root;
      end Tree;

      Left : constant Folder_Ptr := Tree (90, 60, 40, 25, 10, 0);
   begin
      Assert_Equal
        (Render (Left, 26, 14),
         "+2019--------------------+" & LF &
         "|........................|" & LF &
         "|........................|" & LF &
         "|........................|" & LF &
         "|........................|" & LF &
         "+------------------------+" & LF &
         "+2020------++2021--------+" & LF &
         "|..........||............|" & LF &
         "|..........||............|" & LF &
         "|..........|+------------+" & LF &
         "|..........|+music--++do~+" & LF &
         "|..........||.......||...|" & LF &
         "|..........||.......||...|" & LF &
         "+----------++-------++---+" & LF);

      --  Other sizes, a folder less, and one that is new
      Assert_Equal
        (Render (Tree (30, 60, 45, 0, 10, 30), 26, 14, Align_To => Left),
         "+2019--------------------+" & LF &
         "|........................|" & LF &
         "+------------------------+" & LF &
         "+2020--------++2021------+" & LF &
         "|............||..........|" & LF &
         "|............||..........|" & LF &
         "|............||..........|" & LF &
         "|............|+----------+" & LF &
         "|............|+docs------+" & LF &
         "|............||..........|" & LF &
         "+------------++----------+" & LF &
         "+old---------------------+" & LF &
         "|........................|" & LF &
         "+------------------------+" & LF);

      --  2021 is below 2020 in the left, but in the right it would be too flat
      declare
         Model : constant Folder_Ptr := Tree (50, 26, 24, 0, 0, 0);
         Other : constant Folder_Ptr := Tree (5, 80, 15, 0, 0, 0);
         Above : constant String := Render (Model, 50, 14) (1 .. 50);
         Same  : constant String :=
                   Render (Other, 50, 14, Align_To => Model) (1 .. 50);
      begin
         Assert (Contains (Above, "+2020") and then
                 not Contains (Above, "+2021"));
         Assert (Contains (Same, "+2020") and then
                 Contains (Same, "+2021"));
      end;
   end Alignment;

   ----------------------
   -- Nested_Alignment --
   ----------------------

   procedure Nested_Alignment is
      --  Also with folders that share a box in one of the sides only

      function Tree (One, Two, Extra : Bytes) return Folder_Ptr is
         Root  : constant Folder_Ptr := New_Folder ("root");
         Outer : constant Folder_Ptr := New_Folder ("outer", Root);
         Inner : constant Folder_Ptr := New_Folder ("inner", Outer);
      begin
         Add_File (New_Folder ("one", Inner), One, Unmatched);
         Add_File (New_Folder ("two", Inner), Two, Unmatched);
         Add_File (Outer, Extra, Unmatched);
         return Root;
      end Tree;

      function Is_First (Text, Left, Right : String) return Boolean
      is (Ada.Strings.Fixed.Index (Text, Left)
          < Ada.Strings.Fixed.Index (Text, Right));

      Small : constant Folder_Ptr := Tree (10, 20, 0);
   begin
      Assert (Is_First (Render (Small, 60, 16), "+two", "+one"));

      for Extra in Bytes range 0 .. 1 loop
         declare
            Large : constant Folder_Ptr := Tree (20, 10, Extra * 5);
         begin
            Assert (Is_First (Render (Large, 60, 16), "+one", "+two"));
            Assert (Is_First (Render (Large, 60, 16, Align_To => Small),
                              "+two", "+one"));
            Assert (Is_First (Render (Small, 60, 16, Align_To => Large),
                              "+one", "+two"));
         end;
      end loop;
   end Nested_Alignment;

   -----------------
   -- Small_Guide --
   -----------------

   procedure Small_Guide is
      --  Folders that would be too small to be nested in the other side

      function Tree (Big, One, Two, Rest : Bytes) return Folder_Ptr is
         Root  : constant Folder_Ptr := New_Folder ("root");
         Outer : constant Folder_Ptr := New_Folder ("outer", Root);
         Inner : constant Folder_Ptr := New_Folder ("inner", Outer);
      begin
         Add_File (New_Folder ("big", Root), Big, Unmatched);
         Add_File (New_Folder ("rest", Outer), Rest, Unmatched);
         Add_File (New_Folder ("one", Inner), One, Unmatched);
         Add_File (New_Folder ("two", Inner), Two, Unmatched);
         return Root;
      end Tree;

      Guide : constant Folder_Ptr := Tree (1_000_000, 3, 2, 1);
      Root  : constant Folder_Ptr := Tree (1, 4_000, 5_000, 1_000);
   begin
      for Width in 40 .. 90 loop
         for Height in 16 .. 30 loop
            declare
               Text : constant String :=
                        Render (Root, Width, Height, Align_To => Guide);
               One  : constant Natural :=
                        Ada.Strings.Fixed.Index (Text, "+one");
               Two  : constant Natural :=
                        Ada.Strings.Fixed.Index (Text, "+two");
            begin
               --  The order is still that of the guide
               Assert (One > 0 and then One < Two, Text);
            end;
         end loop;
      end loop;
   end Small_Guide;

   -----------
   -- Names --
   -----------

   procedure Names is
      Root : constant Folder_Ptr := New_Folder ("root");

      procedure Add (Name : String) is
      begin
         Add_File (New_Folder (Name, Root), 100, Doomed);
      end Add;
   begin
      Add (U ("canción"));
      Add ("cancio" & U ((1 => Wide_Wide_Character'Val (16#301#))) & "n");
      Add (U ("日本語のとても長いフォルダ"));
      Add ("bad" & Character'Val (16#FF#) & "utf");
      Add ("esc" & ASCII.ESC & "[2J" & LF);
      Add ("a very long name that does not fit anywhere");
      Add ("");

      for Mode in Modes loop
         for Width in 5 .. 90 loop
            declare
               Text : constant String := Render (Root, Width, 12, Mode);
            begin
               Assert (not Contains (Text, ASCII.ESC & "[2J"));
            end;
         end loop;
      end loop;

      Assert (Contains (Render (Root, 120, 12), "#canci?n#"));
      Assert (Contains (Render (Root, 120, 12), "#bad?utf#"));
      Assert (Contains (Render (Root, 120, 12), "#esc?[2J?#"));
      Assert (Contains (Render (Root, 120, 12), "~#"));
      Assert (Contains (Render (Root, 120, 12, ANSI), U ("canción")));
      Assert (Contains (Render (Root, 120, 12, UTF8), U ("█canción█")));
      Assert (Contains (Render (Root, 120, 12, UTF8), U ("█日本語")));
      Assert (Contains (Render (Root, 120, 12, UTF8), U ("…█")));
   end Names;

   ----------------
   -- Many_Boxes --
   ----------------

   procedure Many_Boxes is
   begin
      for Count in 1 .. 40 loop
         declare
            Root  : constant Folder_Ptr := New_Folder ("root");
            Other : constant Folder_Ptr := New_Folder ("other");
         begin
            for I in 1 .. Count loop
               declare
                  Child : constant Folder_Ptr :=
                            New_Folder ("child" & I'Image, Root);
               begin
                  Add_File (Child, Bytes (I) ** 3, Statuses'Val (I mod 3));
                  Add_File (New_Folder ("sub", Child), 7, Doomed);

                  if I mod 3 /= 0 then
                     Add_File (New_Folder ("child" & I'Image, Other),
                               Bytes (Count - I) ** 2, Doomed);
                  end if;
                  Add_File (New_Folder ("other" & I'Image, Other),
                            Bytes (I), Unmatched);
               end;
            end loop;

            for Height in 3 .. 20 loop
               for Step in 1 .. 12 loop
                  declare
                     Text : constant String :=
                              Render (Root, Step * 8 - 3, Height);
                  begin
                     Assert (Count < 40 or else Step > 1
                             or else Contains (Text, "++"));

                     --  Same contents must be drawn in the same way
                     Assert_Equal
                       (Render (Root, Step * 8 - 3, Height,
                                Align_To => Root),
                        Text);

                     --  Just check that it's always possible
                     Assert (Render (Other, Step * 8 - 3, Height,
                                     Align_To => Root)'Length
                             = Text'Length);
                  end;
               end loop;
            end loop;
         end;
      end loop;
   end Many_Boxes;

begin
   Exact_Output;
   Nesting;
   Small_Data;
   Links;
   Alignment;
   Nested_Alignment;
   Small_Guide;
   Names;
   Many_Boxes;

   Assert (Image (0) = "0 B");
   Assert (Image (1023) = "1023 B");
   Assert (Image (1536) = "1.5 KB");
   Assert (Image (Bytes'Last) = "8.0 EB");
end Defol_Tests.Treemap;
