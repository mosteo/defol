pragma Alire_Test;

with Ada.Strings.Fixed;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;

with AnsiAda;

with Defol_Treemap; use Defol_Treemap;

with GNAT.IO;

with Umwi;

procedure Defol_Tests.Treemap is

   LF : constant Character := ASCII.LF;

   function U (S          : Wide_Wide_String;
               Output_BOM : Boolean := False) return String
               renames Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Encode;

   ------------
   -- Render --
   ------------

   function Render (Root          : Folder_Ptr;
                    Width, Height : Positive;
                    Mode          : Modes := Plain) return String
   is
      --  Also checks that all lines have the exact width
      Map : Canvas (Width, Height, Mode);

      function Lines (Row : Positive) return String
      is (Line (Map, Row) & LF
          & (if Row < Height then Lines (Row + 1) else ""));
   begin
      Draw (Map, Root, 1, 1, Width, Height);

      for Row in 1 .. Height loop
         declare
            Text : constant String := AnsiAda.Scrub (Line (Map, Row));
            Used : constant Natural :=
                     Umwi.Count (Umwi.UTF8_String (Text)).Width;
         begin
            Assert (Used = Width,
                    "Expected width" & Width'Image & " but got" & Used'Image
                    & " in: " & Text);
            Assert (Mode = ANSI
                    or else (for all Char of Text => Char in ' ' .. '~'),
                    "Not plain: " & Text);
         end;
      end loop;

      return Lines (1);
   end Render;

   --------------
   -- Contains --
   --------------

   function Contains (Text, Pattern : String) return Boolean
   is (Ada.Strings.Fixed.Index (Text, Pattern) > 0);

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
   end Links;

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
   end Names;

   ----------------
   -- Many_Boxes --
   ----------------

   procedure Many_Boxes is
   begin
      for Count in 1 .. 40 loop
         declare
            Root : constant Folder_Ptr := New_Folder ("root");
         begin
            for I in 1 .. Count loop
               declare
                  Child : constant Folder_Ptr :=
                            New_Folder ("child" & I'Image, Root);
               begin
                  Add_File (Child, Bytes (I) ** 3, Statuses'Val (I mod 3));
                  Add_File (New_Folder ("sub", Child), 7, Doomed);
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
   Names;
   Many_Boxes;

   Assert (Image (0) = "0 B");
   Assert (Image (1023) = "1023 B");
   Assert (Image (1536) = "1.5 KB");
   Assert (Image (Bytes'Last) = "8.0 EB");
end Defol_Tests.Treemap;
