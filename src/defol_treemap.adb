with AAA.Strings;

with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;

with AnsiAda;

with Umwi;

package body Defol_Treemap is

   package UTF renames Ada.Strings.UTF_Encoding;

   subtype WWChar is Wide_Wide_Character;
   subtype WWString is Wide_Wide_String;

   function U (S          : WWString;
               Output_BOM : Boolean := False) return UTF.UTF_8_String
               renames UTF.Wide_Wide_Strings.Encode;

   Nest_Width  : constant := 24;
   Nest_Height : constant := 8;
   --  Folders in boxes smaller than this don't show their subfolders

   type Area is record
      X, Y, Width, Height : Positive;
   end record;

   type Box is record
      Label      : Unbounded_String;
      Style      : Styles     := Name_Unmatched;
      Folder     : Folder_Ptr := null;
      Files_Only : Boolean    := False;
      --  Leave out the subfolders of Folder
      Size       : Bytes      := 0;
   end record;

   function Larger (L, R : Box) return Boolean
   is (L.Size > R.Size
       or else (L.Size = R.Size and then L.Label < R.Label));

   package Box_Vectors is new Ada.Containers.Vectors (Positive, Box);
   package Box_Sorting is new Box_Vectors.Generic_Sorting (Larger);

   Fill_Style : constant array (Statuses) of Styles :=
                  (Unmatched => Fill_Unmatched,
                   Kept      => Fill_Kept,
                   Linked    => Fill_Linked,
                   Doomed    => Fill_Doomed);

   Name_Style : constant array (Statuses) of Styles :=
                  (Unmatched => Name_Unmatched,
                   Kept      => Name_Kept,
                   Linked    => Name_Doomed,
                   Doomed    => Name_Doomed);

   -----------
   -- Glyph --
   -----------

   function Glyph (Status : Statuses; Mode : Modes) return String
   is (case Mode is
          when Plain =>
            (case Status is
                when Unmatched => ".",
                when Kept      => "=",
                when Linked    => "%",
                when Doomed    => "#"),
          when ANSI  =>
            (case Status is
                when Unmatched => U ("░"),
                when Kept      => U ("▒"),
                when Linked    => U ("▓"),
                when Doomed    => U ("█")));

   --------------
   -- Sequence --
   --------------

   function Sequence (Style : Styles) return String is
      use AnsiAda;
   begin
      return
        (case Style is
            when Blank | Border | Name_Unmatched => "",
            when Fill_Unmatched => AnsiAda.Style (Dim),
            when Fill_Kept      => Foreground (Green),
            when Fill_Linked    => Foreground (Yellow),
            when Fill_Doomed    => Foreground (Red),
            when Name_Kept      => AnsiAda.Style (Bright)
                                   & Foreground (Black)
                                   & Background (Green),
            when Name_Doomed    => AnsiAda.Style (Bright)
                                   & Foreground (Light_Grey)
                                   & Background (Red));
   end Sequence;

   -----------
   -- Paint --
   -----------

   function Paint (Text  : String;
                   Style : Styles;
                   Mode  : Modes) return String
   is (if Mode = Plain or else Sequence (Style) = ""
       then Text
       else Sequence (Style) & Text & AnsiAda.Reset);

   -----------
   -- Clean --
   -----------

   function Clean (Text : String; Mode : Modes) return WWString is

      ------------
      -- Decode --
      ------------

      function Decode return WWString is
      begin
         return UTF.Wide_Wide_Strings.Decode (Text);
      exception
         when UTF.Encoding_Error =>
            return Result : WWString (1 .. Text'Length) do
               for I in Result'Range loop
                  Result (I) :=
                    WWChar'Val
                      (Character'Pos (Text (Text'First + I - 1)));
                  if WWChar'Pos (Result (I)) > 127 then
                     Result (I) := '?';
                  end if;
               end loop;
            end return;
      end Decode;

      Result : WWString := Decode;
   begin
      for Char of Result loop
         case WWChar'Pos (Char) is
            when 0 .. 31 | 127 .. 159
               | 16#2028# .. 16#202E#   --  Separators and direction changes
               | 16#2066# .. 16#2069# => Char := '?';
            when 32 .. 126            => null;
            when others               =>
               if Mode = Plain then
                  Char := '?';
               end if;
         end case;
      end loop;

      return Result;
   end Clean;

   ---------------
   -- Printable --
   ---------------

   function Printable (Text : String; Mode : Modes) return String
   is (U (Clean (Text, Mode)));

   -----------------
   -- Sample_Name --
   -----------------

   function Sample_Name (Name   : String;
                         Status : Name_Statuses;
                         Mode   : Modes) return String
   is (if Mode = Plain
       then Glyph (Status, Mode) & Name & Glyph (Status, Mode)
       else Paint (Name, Name_Style (Status), Mode));

   ------------
   -- Sample --
   ------------

   function Sample (Status : Statuses; Mode : Modes) return String
   is (Paint (Glyph (Status, Mode), Fill_Style (Status), Mode));

   -----------
   -- Image --
   -----------

   function Image (Size : Bytes) return String is
      type Tenths is delta 0.1 digits 18;
      type Units is (B, KB, MB, GB, TB, PB, EB);
      Value : Long_Float := Long_Float (Size);
      Unit  : Units := B;
   begin
      while Value >= 1024.0 and then Unit < Units'Last loop
         Value := Value / 1024.0;
         Unit  := Units'Succ (Unit);
      end loop;

      return AAA.Strings.Trim (if Unit = B
                               then Size'Image
                               else Tenths (Value)'Image)
        & " " & Unit'Image;
   end Image;

   -----------
   -- Right --
   -----------

   function Right (Text : String; Width : Positive) return String
   is ((1 .. Integer'Max (1, Width - Text'Length) => ' ') & Text);

   -----------
   -- Image --
   -----------

   function Image (This : Amount) return String
   is (Right (Image (This.Size), Size_Width)
       & Right (AAA.Strings.Trim (This.Files'Image), Files_Width));

   ----------------
   -- New_Folder --
   ----------------

   function New_Folder (Name   : String;
                        Parent : Folder_Ptr := null) return Folder_Ptr
   is
      Result : constant Folder_Ptr :=
        new Folder'(Length => Name'Length,
                    Name   => Name,
                    Parent => Parent,
                    others => <>);
   begin
      if Parent /= null then
         Parent.Contents.Append ((Is_Folder => True, Folder => Result));
      end if;

      return Result;
   end New_Folder;

   --------------
   -- Add_File --
   --------------

   procedure Add_File (Parent  : Folder_Ptr;
                       Size    : Bytes;
                       Status  : Statuses;
                       Skipped : Boolean := False)
   is
      Files    : Segment := (Size, Status);
      Ancestor : Folder_Ptr := Parent;
   begin
      while Ancestor /= null loop
         Ancestor.Usage (Status) := Ancestor.Usage (Status) + (Size, 1);
         if Skipped then
            Ancestor.Skipped := Ancestor.Skipped + (Size, 1);
         end if;
         Ancestor := Ancestor.Parent;
      end loop;

      if Size = 0 then
         return; --  Nothing to draw
      end if;

      --  Extend the last segment when possible

      if not Parent.Contents.Is_Empty then
         declare
            Last : constant Content := Parent.Contents.Last_Element;
         begin
            if not Last.Is_Folder and then Last.Files.Status = Status then
               Files.Size := Files.Size + Last.Files.Size;
               Parent.Contents.Delete_Last;
            end if;
         end;
      end if;

      Parent.Contents.Append ((Is_Folder => False, Files => Files));
   end Add_File;

   -----------
   -- Usage --
   -----------

   function Usage (This : Folder_Ptr) return Status_Amounts is (This.Usage);

   -------------
   -- Skipped --
   -------------

   function Skipped (This : Folder_Ptr) return Amount is (This.Skipped);

   -----------
   -- Total --
   -----------

   function Total (This : Folder_Ptr) return Amount
   is (This.Usage (Unmatched) + This.Usage (Kept)
       + This.Usage (Linked) + This.Usage (Doomed));

   -------------------
   -- Fully_Matched --
   -------------------

   function Fully_Matched (This : Folder_Ptr) return Boolean
   is (This.Usage (Unmatched).Files = 0 and then Total (This).Files > 0);

   ------------------
   -- Fully_Doomed --
   ------------------

   function Fully_Doomed (This : Folder_Ptr) return Boolean
   is (Fully_Matched (This) and then This.Usage (Kept).Files = 0);

   --------------
   -- Boxes_In --
   --------------

   function Boxes_In (This : Folder_Ptr) return Box_Vectors.Vector is
      --  One per subfolder plus one for the files directly in the folder,
      --  larger first and ignoring the ones without data.

      Files_Size : Bytes := 0;

      --------------
      -- Style_Of --
      --------------

      function Style_Of (Child : Folder_Ptr) return Styles
      is (Name_Style (if Fully_Doomed (Child) then Doomed
                      elsif Fully_Matched (Child) then Kept
                      else Unmatched));

      -------------
      -- New_Box --
      -------------

      function New_Box (Child : Folder_Ptr) return Box is
         Result : Box :=
                    (Label  => To_Unbounded_String (Child.Name),
                     Style  => Style_Of (Child),
                     Folder => Child,
                     Size   => Size (Child),
                     others => <>);
      begin
         --  Collapse folders whose only data is in a single subfolder, unless
         --  names would have to be marked differently.

         loop
            declare
               Next : Folder_Ptr;
            begin
               for Item of Result.Folder.Contents loop
                  if Item.Is_Folder
                    and then Size (Item.Folder) = Result.Size
                    and then Style_Of (Item.Folder) = Result.Style
                  then
                     Next := Item.Folder;
                  end if;
               end loop;

               exit when Next = null;

               Append (Result.Label, "/" & Next.Name);
               Result.Folder := Next;
            end;
         end loop;

         return Result;
      end New_Box;

   begin
      return Result : Box_Vectors.Vector do
         for Item of This.Contents loop
            if not Item.Is_Folder then
               Files_Size := Files_Size + Item.Files.Size;
            elsif Size (Item.Folder) > 0 then
               Result.Append (New_Box (Item.Folder));
            end if;
         end loop;

         if Files_Size > 0 then
            Result.Append
              (Box'(Label      => To_Unbounded_String ("(files)"),
                    Folder     => This,
                    Files_Only => True,
                    Size       => Files_Size,
                    others     => <>));
         end if;

         Box_Sorting.Sort (Result);
      end return;
   end Boxes_In;

   ----------
   -- Fill --
   ----------

   procedure Fill (This  : in out Canvas;
                   Boxes : Box_Vectors.Vector;
                   Where : Area)
   is
      Last : constant Natural := Where.Width * Where.Height - 1;

      type Weights is array (Statuses) of Long_Float;

      Weight : array (0 .. Last) of Weights := (others => (others => 0.0));
      --  Bytes of each status in every cell

      Status : array (0 .. Last) of Statuses;
      Count  : array (Statuses) of Natural := (others => 0);
      --  Final status of each cell, and cells with that status

      Used   : array (Statuses) of Boolean := (others => False);
      Total  : Bytes := 0;
      Done   : Long_Float := 0.0;
      --  Position of the last drawn file, in cells

      ---------
      -- Add --
      ---------

      procedure Add (Files : Segment) is
         Final : constant Long_Float :=
           Done + Long_Float (Files.Size) / Long_Float (Total)
                * Long_Float (Last + 1);
         First : constant Natural :=
           Natural'Min (Last, Natural (Long_Float'Floor (Done)));
      begin
         Used (Files.Status) := True;

         for I in First .. Last loop
            exit when Long_Float (I) >= Final;
            Weight (I) (Files.Status) := Weight (I) (Files.Status)
              + Long_Float'Min (Final, Long_Float (I + 1))
              - Long_Float'Max (Done, Long_Float (I));
         end loop;

         Done := Final;
      end Add;

      ---------
      -- Add --
      ---------

      procedure Add (Folder : Folder_Ptr; Files_Only : Boolean) is
      begin
         for Item of Folder.Contents loop
            if not Item.Is_Folder then
               Add (Item.Files);
            elsif not Files_Only then
               Add (Item.Folder, Files_Only => False);
            end if;
         end loop;
      end Add;

   begin
      for Box of Boxes loop
         Total := Total + Box.Size;
      end loop;

      for Box of Boxes loop
         Add (Box.Folder, Box.Files_Only);
      end loop;

      --  Each cell gets the status that uses most of it

      for I in Status'Range loop
         Status (I) := Statuses'Last;
         for S in reverse Statuses loop
            if Weight (I) (S) > Weight (I) (Status (I)) then
               Status (I) := S;
            end if;
         end loop;
         Count (Status (I)) := Count (Status (I)) + 1;
      end loop;

      --  Don't hide small amounts of data as long as there are cells to spare

      for S in Statuses loop
         if Used (S) and then Count (S) = 0 then
            declare
               Best : Integer := -1;
            begin
               for I in Status'Range loop
                  if Count (Status (I)) > 1
                    and then (Best = -1
                              or else Weight (I) (S) > Weight (Best) (S))
                  then
                     Best := I;
                  end if;
               end loop;

               if Best /= -1 then
                  Count (Status (Best)) := Count (Status (Best)) - 1;
                  Status (Best) := S;
                  Count (S) := 1;
               end if;
            end;
         end if;
      end loop;

      for I in Status'Range loop
         This.Cells (Where.Y + I / Where.Width,
                     Where.X + I mod Where.Width) :=
           (To_Unbounded_String (Glyph (Status (I), This.Mode)),
            Fill_Style (Status (I)));
      end loop;
   end Fill;

   ----------------
   -- Draw_Label --
   ----------------

   procedure Draw_Label (This  : in out Canvas;
                         Label : String;
                         Style : Styles;
                         X, Y  : Positive;
                         Width : Positive)
   is
      Marked : constant Boolean :=
                 This.Mode = Plain and then Style in Name_Kept | Name_Doomed;
      Mark   : constant String :=
                 Glyph ((if Style = Name_Doomed then Doomed else Kept),
                        Plain);

      Room   : constant Positive := (if Marked then Width - 2 else Width);
      --  For the text itself

      Text   : constant WWString := Clean (Label, This.Mode);
      Start  : constant Positive := (if Marked then X + 1 else X);
      Used   : Natural := 0;

      -----------------
      -- Width_Until --
      -----------------

      function Width_Until (Last : Natural) return Natural
      is (Umwi.Count (Text (Text'First .. Last)).Width);

      Fits   : constant Boolean := Width_Until (Text'Last) <= Room;
      Usable : constant Natural := (if Fits then Room else Room - 1);
      --  Leave space for the ellipsis

   begin
      for I in Text'Range loop
         declare
            Char     : constant String  := U (Text (I .. I));
            New_Used : constant Natural := Width_Until (I);
         begin
            exit when New_Used > Usable;

            if New_Used > Used then
               This.Cells (Y, Start + Used) :=
                 (To_Unbounded_String (Char), Style);
               for Covered in Used + 1 .. New_Used - 1 loop
                  This.Cells (Y, Start + Covered) :=
                    (Null_Unbounded_String, Style);
               end loop;
               Used := New_Used;
            elsif Used > 0 then
               --  It combines with the previous character, which may be wide
               for Column in reverse Start .. Start + Used - 1 loop
                  if This.Cells (Y, Column).Text /= Null_Unbounded_String then
                     Append (This.Cells (Y, Column).Text, Char);
                     exit;
                  end if;
               end loop;
            end if;
         end;
      end loop;

      if not Fits then
         This.Cells (Y, Start + Used) :=
           (To_Unbounded_String (if This.Mode = Plain then "~" else U ("…")),
            Style);
         Used := Used + 1;
      end if;

      if Marked then
         This.Cells (Y, X) := (To_Unbounded_String (Mark), Style);
         This.Cells (Y, Start + Used) := (To_Unbounded_String (Mark), Style);
      end if;
   end Draw_Label;

   ----------------
   -- Draw_Frame --
   ----------------

   procedure Draw_Frame (This  : in out Canvas;
                         Label : String;
                         Style : Styles;
                         Where : Area)
   is
      Right  : constant Positive := Where.X + Where.Width - 1;
      Bottom : constant Positive := Where.Y + Where.Height - 1;

      ---------
      -- Set --
      ---------

      procedure Set (Row, Column : Positive;
                     ASCII_Char  : Character;
                     Char        : WWChar)
      is
      begin
         This.Cells (Row, Column) :=
           (To_Unbounded_String (if This.Mode = Plain
                                 then (1 => ASCII_Char)
                                 else U ((1 => Char))),
            Border);
      end Set;

   begin
      for Column in Where.X + 1 .. Right - 1 loop
         Set (Where.Y, Column, '-', '─');
         Set (Bottom, Column, '-', '─');
      end loop;

      for Row in Where.Y + 1 .. Bottom - 1 loop
         Set (Row, Where.X, '|', '│');
         Set (Row, Right, '|', '│');
      end loop;

      Set (Where.Y, Where.X, '+', '┌');
      Set (Where.Y, Right, '+', '┐');
      Set (Bottom, Where.X, '+', '└');
      Set (Bottom, Right, '+', '┘');

      Draw_Label (This, Label, Style, Where.X + 1, Where.Y, Where.Width - 2);
   end Draw_Frame;

   ----------------
   -- Draw_Boxes --
   ----------------

   procedure Draw_Boxes (This  : in out Canvas;
                         Boxes : Box_Vectors.Vector;
                         Where : Area)
   is
      Inside : constant Area := (Where.X + 1,
                                 Where.Y + 1,
                                 Where.Width - 2,
                                 Where.Height - 2);

      --------------
      -- Draw_One --
      --------------

      procedure Draw_One (Box : Defol_Treemap.Box) is
      begin
         Draw_Frame (This, To_String (Box.Label), Box.Style, Where);

         --  Folders that are fully duplicated and in which everything is to
         --  be kept, or everything deleted, have no more detail to show.

         if not Box.Files_Only
           and then not (Fully_Matched (Box.Folder)
                         and then Size (Box.Folder) in
                           Box.Folder.Usage (Kept).Size
                         | Box.Folder.Usage (Linked).Size
                         | Box.Folder.Usage (Doomed).Size)
           and then Where.Width >= Nest_Width
           and then Where.Height >= Nest_Height
           and then (for some Item of Box.Folder.Contents =>
                       Item.Is_Folder and then Size (Item.Folder) > 0)
         then
            Draw_Boxes (This, Boxes_In (Box.Folder), Inside);
         else
            Fill (This, Boxes, Inside);
         end if;
      end Draw_One;

      Can_Split_Width  : constant Boolean := Where.Width >= 2 * Min_Width;
      Can_Split_Height : constant Boolean := Where.Height >= 2 * Min_Height;

      -----------
      -- Split --
      -----------

      procedure Split is
         Total  : Long_Float := 0.0;
         First  : Long_Float := 0.0; --  Size of the first group
         Last   : Positive   := 1;   --  Last box in the first group

         -------------
         -- Portion --
         -------------

         function Portion (Length, Min : Positive) return Positive
         is (Integer'Max
             (Min,
              Integer'Min (Length - Min,
                           Integer (Long_Float (Length) * First / Total))));

         Former, Latter : Box_Vectors.Vector;
         Cut            : Positive;
      begin
         for Box of Boxes loop
            Total := Total + Long_Float (Box.Size);
         end loop;

         --  Find the most balanced groups

         First := Long_Float (Boxes.First_Element.Size);
         while Last < Boxes.Last_Index - 1 loop
            declare
               Next : constant Long_Float :=
                        First + Long_Float (Boxes (Last + 1).Size);
            begin
               exit when abs (Next - Total / 2.0) >= abs (First - Total / 2.0);
               First := Next;
               Last  := Last + 1;
            end;
         end loop;

         for I in Boxes.First_Index .. Boxes.Last_Index loop
            if I <= Last then
               Former.Append (Boxes (I));
            else
               Latter.Append (Boxes (I));
            end if;
         end loop;

         --  Characters are about twice as tall as they are wide

         if Can_Split_Width
           and then (Where.Width >= 2 * Where.Height
                     or else not Can_Split_Height)
         then
            Cut := Portion (Where.Width, Min_Width);
            Draw_Boxes (This, Former,
                        (Where.X, Where.Y, Cut, Where.Height));
            Draw_Boxes (This, Latter,
                        (Where.X + Cut, Where.Y,
                         Where.Width - Cut, Where.Height));
         else
            Cut := Portion (Where.Height, Min_Height);
            Draw_Boxes (This, Former,
                        (Where.X, Where.Y, Where.Width, Cut));
            Draw_Boxes (This, Latter,
                        (Where.X, Where.Y + Cut,
                         Where.Width, Where.Height - Cut));
         end if;
      end Split;

   begin
      if Boxes.Is_Empty then
         return;
      elsif Boxes.Last_Index = 1 then
         Draw_One (Boxes.First_Element);
      elsif Can_Split_Width or else Can_Split_Height then
         Split;
      else
         Draw_Frame (This,
                     "+" & AAA.Strings.Trim (Boxes.Last_Index'Image),
                     Name_Unmatched,
                     Where);
         Fill (This, Boxes, Inside);
      end if;
   end Draw_Boxes;

   ----------
   -- Draw --
   ----------

   procedure Draw (This   : in out Canvas;
                   Root   : Folder_Ptr;
                   X, Y   : Positive;
                   Width  : Positive;
                   Height : Positive)
   is
   begin
      Draw_Boxes (This, Boxes_In (Root), (X, Y, Width, Height));

      if Size (Root) = 0 then
         Draw_Frame (This, "(no data)", Name_Unmatched,
                     (X, Y, Width, Height));
      end if;
   end Draw;

   ----------
   -- Line --
   ----------

   function Line (This : Canvas; Row : Positive) return String is
      Result : Unbounded_String;
      First  : Positive := 1;
      Run    : Unbounded_String;
   begin
      --  Paint together consecutive cells with the same style

      for Column in 1 .. This.Width loop
         Append (Run, This.Cells (Row, Column).Text);

         if Column = This.Width
           or else This.Cells (Row, Column + 1).Style
                   /= This.Cells (Row, First).Style
         then
            Append (Result,
                    Paint (To_String (Run),
                           This.Cells (Row, First).Style,
                           This.Mode));
            Run   := Null_Unbounded_String;
            First := Integer'Min (Column + 1, This.Width);
         end if;
      end loop;

      return To_String (Result);
   end Line;

end Defol_Treemap;
