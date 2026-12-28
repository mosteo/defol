private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;

package Defol_Treemap is

   --  Draws treemaps with text characters. A treemap shows folders as boxes
   --  with an area proportional to their size, filled according to what would
   --  happen to the data in them.

   --  This is independent of the generic Defol so it can be used without
   --  launching its tasks.

   type Modes is
     (Plain, --  Pure ASCII, no colors
      UTF8,  --  Unicode blocks, no colors nor any other escape sequences
      ANSI); --  Same, but with colors

   type Statuses is
     (Unmatched, --  Not found elsewhere, or not compared
      Kept,      --  Found elsewhere, but not to be deleted
      Linked,    --  To be deleted, but without freeing any space
      Doomed);   --  Found elsewhere and to be deleted

   subtype Deleted_Statuses is Statuses range Linked .. Doomed;

   subtype Bytes is Long_Long_Integer range 0 .. Long_Long_Integer'Last;

   type Amount is record
      Size  : Bytes   := 0;
      Files : Natural := 0;
   end record;

   function "+" (L, R : Amount) return Amount
   is (L.Size + R.Size, L.Files + R.Files);

   type Status_Amounts is array (Statuses) of Amount;

   -----------
   -- Trees --
   -----------

   type Folder (<>) is limited private;

   type Folder_Ptr is access Folder;

   function New_Folder (Name   : String;
                        Parent : Folder_Ptr := null) return Folder_Ptr;

   procedure Add_File (Parent  : Folder_Ptr;
                       Size    : Bytes;
                       Status  : Statuses;
                       Skipped : Boolean := False)
     with Pre => not Skipped or else Status = Unmatched;
   --  Files should be added in the order in which they are to be drawn. Files
   --  without data aren't drawn, but they are counted. Skipped is for those
   --  that were not compared, which are counted also separately. Anything that
   --  isn't a regular file can be added as a skipped file without data.

   function Usage (This : Folder_Ptr) return Status_Amounts;
   --  In the folder and below, by status

   function Skipped (This : Folder_Ptr) return Amount;
   --  Portion of the unmatched files that were not compared

   function Total (This : Folder_Ptr) return Amount;
   --  Everything in the folder and below

   function Size (This : Folder_Ptr) return Bytes is (Total (This).Size);

   subtype Name_Statuses is Statuses with
     Static_Predicate => Name_Statuses in Kept | Doomed;

   function Fully_Matched (This : Folder_Ptr) return Boolean;
   --  True when all the files in the folder and below exist elsewhere,
   --  including those without data.

   function Fully_Doomed (This : Folder_Ptr) return Boolean;
   --  True when, besides, all of it is to be deleted

   -------------
   -- Drawing --
   -------------

   Min_Width  : constant := 5;
   Min_Height : constant := 3;
   --  Of a box

   type Canvas (Width, Height : Positive;
                Mode          : Modes) is limited private;

   procedure Draw (This     : in out Canvas;
                   Root     : Folder_Ptr;
                   X, Y     : Positive;
                   Width    : Positive;
                   Height   : Positive;
                   Align_To : Folder_Ptr := null)
     with Pre => Width >= Min_Width
     and then Height >= Min_Height
     and then X + Width - 1 <= This.Width
     and then Y + Height - 1 <= This.Height;
   --  Draw the contents of Root in the given area. The root itself doesn't
   --  get a box. When Align_To is given, folders that are also in it get the
   --  same relative place they have when Align_To is drawn with this size, and
   --  the rest go last. Areas still depend only on the size of each folder.

   function Line (This : Canvas; Row : Positive) return String
     with Pre => Row <= This.Height;
   --  UTF-8 with or without ANSI sequences, or plain ASCII, depending on the
   --  mode.

   -------------
   -- Legends --
   -------------

   function Sample (Status : Statuses; Mode : Modes) return String;
   --  How data with this status is drawn

   function Sample_Name (Name   : String;
                         Status : Name_Statuses;
                         Mode   : Modes) return String;
   --  How the name of a fully duplicated folder is drawn. Doomed is for the
   --  ones in which everything is to be deleted.

   function Printable (Text : String; Mode : Modes) return String;
   --  Replace control and undecodable characters. In Plain mode, replace also
   --  anything that isn't ASCII.

   function Image (Size : Bytes) return String;
   --  With the most appropriate unit

   Size_Width   : constant := 10;
   Files_Width  : constant := 7;
   Amount_Width : constant := Size_Width + Files_Width;

   function Right (Text : String; Width : Positive) return String;
   --  Align to the right, without ever truncating nor joining columns

   function Image (This : Amount) return String;
   --  Two aligned columns with the above widths

private

   use Ada.Strings.Unbounded;

   type Segment is record
      Size   : Bytes;
      Status : Statuses;
   end record;

   type Content (Is_Folder : Boolean := False) is record
      case Is_Folder is
         when True  => Folder : Folder_Ptr;
         when False => Files  : Segment;
      end case;
   end record;
   --  Consecutive files with the same status are stored as a single segment

   package Content_Vectors is new Ada.Containers.Vectors (Positive, Content);

   type Folder (Length : Natural) is limited record
      Name       : String (1 .. Length);
      Parent     : Folder_Ptr;
      Contents   : Content_Vectors.Vector;
      Usage      : Status_Amounts; --  Including subfolders
      Skipped    : Amount;         --  Including subfolders
   end record;

   type Styles is (Blank,
                   Border,
                   Fill_Unmatched, Fill_Kept, Fill_Linked, Fill_Doomed,
                   Name_Unmatched, Name_Kept, Name_Doomed);

   type Cell is record
      Text  : Unbounded_String := To_Unbounded_String (" ");
      --  UTF-8. Empty when covered by a wide character in the previous cell.
      Style : Styles := Blank;
   end record;

   type Cells is array (Positive range <>, Positive range <>) of Cell;

   type Canvas (Width, Height : Positive;
                Mode          : Modes) is limited
   record
      Cells : Defol_Treemap.Cells (1 .. Height, 1 .. Width);
   end record;

end Defol_Treemap;
