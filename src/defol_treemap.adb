with AAA.Strings;

with Ada.Containers.Ordered_Sets;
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
      Child      : Folder_Ptr := null;
      Folder     : Folder_Ptr := null;
      --  The same one, unless several nested folders share the box. Child is
      --  the outermost and Folder the innermost.
      Files_Only : Boolean    := False;
      --  Leave out the subfolders of Folder
      Size       : Bytes      := 0;
   end record;

   function Larger (L, R : Box) return Boolean
   is (L.Size > R.Size
       or else (L.Size = R.Size and then L.Label < R.Label));

   package Box_Vectors is new Ada.Containers.Vectors (Positive, Box);
   package Box_Sorting is new Box_Vectors.Generic_Sorting (Larger);

   function Same_Place (L, R : Box) return Boolean
   is (L.Files_Only = R.Files_Only
       and then (L.Files_Only or else L.Child.Name = R.Child.Name));
   --  For boxes in different trees, given that their parents are the same

   function Precedes (L, R : Box) return Boolean
   is (if L.Files_Only or else R.Files_Only
       then L.Files_Only and then not R.Files_Only
       else L.Child.Name < R.Child.Name);

   package Box_Sets is new Ada.Containers.Ordered_Sets
     (Box, Precedes, Same_Place);

   type Box_Groups is array (1 .. 2) of Box_Vectors.Vector;

   type Directions is (Side_By_Side, Stacked);

   Max_Aspect : constant := 5;
   --  Boxes longer than this are avoided when there's an alternative

   type Layout is record
      Boxes : Box_Vectors.Vector;
      Where : Area;
   end record;

   type Layout_Pair is array (1 .. 2) of Layout;

   No_Layout : constant Layout := (Box_Vectors.Empty_Vector, (1, 1, 1, 1));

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
          when UTF8 | ANSI =>
            (case Status is
                when Unmatched => U ("·"),
                when Kept      => U ("░"),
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
   is (if Mode /= ANSI or else Sequence (Style) = ""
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
   is (if Mode /= ANSI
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
                     Child  => Child,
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
                    Child      => This,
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
                 This.Mode /= ANSI and then Style in Name_Kept | Name_Doomed;
      Mark   : constant String :=
                 Glyph ((if Style = Name_Doomed then Doomed else Kept),
                        This.Mode);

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

   ---------------
   -- Can_Split --
   ---------------

   function Can_Split (Where : Area; Direction : Directions) return Boolean
   is (case Direction is
          when Side_By_Side => Where.Width >= 2 * Min_Width,
          when Stacked      => Where.Height >= 2 * Min_Height);

   function Can_Split (Where : Area) return Boolean
   is (for some Direction in Directions => Can_Split (Where, Direction));

   ---------------
   -- Direction --
   ---------------

   function Direction (Where : Area) return Directions
   is (if Can_Split (Where, Side_By_Side)
         and then (Where.Width >= 2 * Where.Height
                   or else not Can_Split (Where, Stacked))
       then Side_By_Side
       else Stacked);
   --  The best one to split the area. Characters are about twice as tall as
   --  they are wide.

   ----------
   -- Size --
   ----------

   function Size (Boxes : Box_Vectors.Vector) return Bytes is
   begin
      return Result : Bytes := 0 do
         for Box of Boxes loop
            Result := Result + Box.Size;
         end loop;
      end return;
   end Size;

   --------------
   -- Balanced --
   --------------

   function Balanced (Boxes : Box_Vectors.Vector) return Box_Groups
     with Pre => Boxes.Last_Index > 1;
   --  Split in two groups as similar as possible, without changing the order

   function Balanced (Boxes : Box_Vectors.Vector) return Box_Groups is
      Half  : constant Long_Float := Long_Float (Size (Boxes)) / 2.0;
      First : Long_Float := Long_Float (Boxes.First_Element.Size);
      Last  : Positive   := 1;
      --  Size of the first group, and last box in it
   begin
      while Last < Boxes.Last_Index - 1 loop
         declare
            Next : constant Long_Float :=
                     First + Long_Float (Boxes (Last + 1).Size);
         begin
            exit when abs (Next - Half) >= abs (First - Half);
            First := Next;
            Last  := Last + 1;
         end;
      end loop;

      return Result : Box_Groups do
         for I in Boxes.First_Index .. Boxes.Last_Index loop
            Result (if I <= Last then 1 else 2).Append (Boxes (I));
         end loop;
      end return;
   end Balanced;

   -------------
   -- Portion --
   -------------

   function Portion (Length : Positive; Groups : Box_Groups) return Natural
   is (Natural (Long_Float (Length) * Long_Float (Size (Groups (1)))
                / Long_Float (Size (Groups (1)) + Size (Groups (2)))));
   --  For the first group, even if it is too small to be drawn

   -----------
   -- Split --
   -----------

   function Split (Where     : Area;
                   Direction : Directions;
                   Groups    : Box_Groups) return Layout_Pair
     with Pre => Can_Split (Where, Direction);

   function Split (Where     : Area;
                   Direction : Directions;
                   Groups    : Box_Groups) return Layout_Pair
   is
      function Cut (Length, Min : Positive) return Positive
      is (Integer'Max
          (Min, Integer'Min (Length - Min, Portion (Length, Groups))));

      First, Second : Area := Where;
   begin
      case Direction is
         when Side_By_Side =>
            First.Width   := Cut (Where.Width, Min_Width);
            Second.X      := Where.X + First.Width;
            Second.Width  := Where.Width - First.Width;
         when Stacked =>
            First.Height  := Cut (Where.Height, Min_Height);
            Second.Y      := Where.Y + First.Height;
            Second.Height := Where.Height - First.Height;
      end case;

      return ((Groups (1), First), (Groups (2), Second));
   end Split;

   -----------
   -- Split --
   -----------

   function Split (This : Layout) return Layout_Pair
   is (Split (This.Where, Direction (This.Where), Balanced (This.Boxes)));
   --  How it is done when there is nothing to align to

   ----------
   -- Fits --
   ----------

   function Fits (Where     : Area;
                  Direction : Directions;
                  Groups    : Box_Groups) return Boolean
   is
      --  Say if boxes would have a reasonable shape, and an area according to
      --  their size. Enlarging them by one character is acceptable, since it's
      --  better to keep the alignment.

      function Is_Long (This : Layout) return Boolean
      is (This.Boxes.Last_Index = 1
          and then Integer'Max (This.Where.Width, 2 * This.Where.Height)
                 > Max_Aspect
                   * Integer'Min (This.Where.Width, 2 * This.Where.Height));

      Length : constant Positive :=
                 (if Direction = Stacked then Where.Height else Where.Width);
      Min    : constant Positive :=
                 (if Direction = Stacked then Min_Height else Min_Width);
   begin
      return Can_Split (Where, Direction)
        and then Portion (Length, Groups) in Min - 1 .. Length - Min + 1
        and then (for all Part of Split (Where, Direction, Groups) =>
                     not Is_Long (Part));
   end Fits;

   -------------
   -- Fitting --
   -------------

   function Fitting (Where     : Area;
                     Preferred : Directions;
                     Groups    : Box_Groups) return Directions
   is
      --  Use the other direction only if there is something to gain

      Other : constant Directions :=
                (if Preferred = Stacked then Side_By_Side else Stacked);
   begin
      if Can_Split (Where, Preferred)
        and then (Fits (Where, Preferred, Groups)
                  or else not Fits (Where, Other, Groups))
      then
         return Preferred;
      else
         return Other;
      end if;
   end Fitting;

   ------------
   -- Common --
   ------------

   function Common (Boxes, Among : Box_Vectors.Vector;
                    Found        : Boolean := True)
                    return Box_Vectors.Vector
   is
      --  Boxes with (or without, if not Found) a counterpart in Among. The
      --  order is kept.
      Set : Box_Sets.Set;
   begin
      for Box of Among loop
         Set.Include (Box);
      end loop;

      return Result : Box_Vectors.Vector do
         for Box of Boxes loop
            if Set.Contains (Box) = Found then
               Result.Append (Box);
            end if;
         end loop;
      end return;
   end Common;

   -------------
   -- Sort_As --
   -------------

   function Sort_As (Boxes, Model : Box_Vectors.Vector)
                     return Box_Vectors.Vector
   is
      --  Leaves out boxes that aren't in the Model
      Set : Box_Sets.Set;
   begin
      for Box of Boxes loop
         Set.Include (Box);
      end loop;

      return Result : Box_Vectors.Vector do
         for Box of Model loop
            if Set.Contains (Box) then
               Result.Append (Set.Element (Set.Find (Box)));
            end if;
         end loop;
      end return;
   end Sort_As;

   ------------
   -- Inside --
   ------------

   function Inside (Where : Area) return Area
   is (X      => Where.X + 1,
       Y      => Where.Y + 1,
       Width  => Positive'Max (1, Where.Width - 2),
       Height => Positive'Max (1, Where.Height - 2));
   --  Areas with a box are always large enough. However, those in a guide may
   --  be too small for boxes, and then only the order in the guide matters.

   ------------------
   -- Inside_Guide --
   ------------------

   function Inside_Guide (Box : Defol_Treemap.Box; Guide : Layout)
                          return Layout
   is
      --  Layout to follow within the box, which will be empty if the same
      --  folder isn't in the guide.

      Partner : constant Box_Vectors.Vector :=
                  Common (Guide.Boxes, Box_Vectors.To_Vector (Box, 1));

      -----------------
      -- Counterpart --
      -----------------

      function Counterpart (Folder : Folder_Ptr) return Folder_Ptr is
         --  Boxes may stand for several nested folders, and not for the same
         --  ones in both sides.
         Parent : Folder_Ptr;
      begin
         if Folder = Box.Child then
            return Partner.First_Element.Child;
         end if;

         Parent := Counterpart (Folder.Parent);
         if Parent /= null then
            for Item of Parent.Contents loop
               if Item.Is_Folder and then Item.Folder.Name = Folder.Name then
                  return Item.Folder;
               end if;
            end loop;
         end if;

         return null;
      end Counterpart;

      Folder : Folder_Ptr;
   begin
      if Partner.Is_Empty then
         return No_Layout;
      elsif Guide.Boxes.Last_Index > 1 and then Can_Split (Guide.Where) then
         for Part of Split (Guide) loop
            if not Common (Part.Boxes, Partner).Is_Empty then
               return Inside_Guide (Box, Part);
            end if;
         end loop;
      end if;

      Folder := Counterpart (Box.Folder);
      return (if Folder = null
              then No_Layout
              else (Boxes_In (Folder), Inside (Guide.Where)));
   end Inside_Guide;

   ----------------
   -- Draw_Boxes --
   ----------------

   procedure Draw_Boxes (This  : in out Canvas;
                         Boxes : Box_Vectors.Vector;
                         Where : Area;
                         Guide : Layout := No_Layout)
   is
      --  Boxes that are also in the Guide are drawn in the same relative
      --  place, and the rest go last.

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
            Draw_Boxes (This, Boxes_In (Box.Folder), Inside (Where),
                        Inside_Guide (Box, Guide));
         else
            Fill (This, Boxes, Inside (Where));
         end if;
      end Draw_One;

      ----------------
      -- Draw_Split --
      ----------------

      procedure Draw_Split (Direction : Directions;
                            Groups    : Box_Groups;
                            Guide_1   : Layout;
                            Guide_2   : Layout)
      is
         Parts : constant Layout_Pair := Split (Where, Direction, Groups);
      begin
         Draw_Boxes (This, Parts (1).Boxes, Parts (1).Where, Guide_1);
         Draw_Boxes (This, Parts (2).Boxes, Parts (2).Where, Guide_2);
      end Draw_Split;

      ------------------
      -- Draw_Aligned --
      ------------------

      procedure Draw_Aligned (Boxes : Box_Vectors.Vector) is
         --  All boxes are in the Guide, and in the same order
         Parts  : Layout_Pair;
         Groups : Box_Groups;
         Model  : constant Directions := Direction (Guide.Where);
      begin
         if not Can_Split (Guide.Where) then
            --  They aren't shown separately there, so only the order matters
            Groups := Balanced (Boxes);
            Draw_Split (Fitting (Where, Direction (Where), Groups), Groups,
                        Guide, Guide);
            return;
         end if;

         Parts  := Split (Guide);
         Groups := (Common (Boxes, Parts (1).Boxes),
                    Common (Boxes, Parts (2).Boxes));

         if Groups (1).Is_Empty then
            Draw_Boxes (This, Boxes, Where, Parts (2));
         elsif Groups (2).Is_Empty then
            Draw_Boxes (This, Boxes, Where, Parts (1));
         else
            --  Don't try to improve on what is already bad in the Guide, or
            --  the same contents could be drawn differently.
            Draw_Split
              ((if Can_Split (Where, Model)
                  and then not Fits (Guide.Where, Model,
                                     (Parts (1).Boxes, Parts (2).Boxes))
                then Model
                else Fitting (Where, Model, Groups)),
               Groups, Parts (1), Parts (2));
         end if;
      end Draw_Aligned;

      Aligned, Unaligned : Box_Vectors.Vector;
   begin
      if Boxes.Is_Empty then
         return;
      elsif Boxes.Last_Index = 1 then
         Draw_One (Boxes.First_Element);
      elsif not Can_Split (Where) then
         Draw_Frame (This,
                     "+" & AAA.Strings.Trim (Boxes.Last_Index'Image),
                     Name_Unmatched,
                     Where);
         Fill (This, Boxes, Inside (Where));
      else
         Aligned   := Sort_As (Boxes, Model => Guide.Boxes);
         Unaligned := Common (Boxes, Guide.Boxes, Found => False);

         if Aligned.Is_Empty then
            for Part of Split ((Boxes, Where)) loop
               Draw_Boxes (This, Part.Boxes, Part.Where);
            end loop;
         elsif Unaligned.Is_Empty then
            Draw_Aligned (Aligned);
         else
            Draw_Split (Fitting (Where, Direction (Where),
                                 (Aligned, Unaligned)),
                        (Aligned, Unaligned),
                        Guide, No_Layout);
         end if;
      end if;
   end Draw_Boxes;

   ----------
   -- Draw --
   ----------

   procedure Draw (This     : in out Canvas;
                   Root     : Folder_Ptr;
                   X, Y     : Positive;
                   Width    : Positive;
                   Height   : Positive;
                   Align_To : Folder_Ptr := null)
   is
      Where : constant Area := (X, Y, Width, Height);
   begin
      Draw_Boxes (This, Boxes_In (Root), Where,
                  Guide => (if Align_To = null
                            then No_Layout
                            else (Boxes_In (Align_To), Where)));

      if Size (Root) = 0 then
         Draw_Frame (This, "(no data)", Name_Unmatched, Where);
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
