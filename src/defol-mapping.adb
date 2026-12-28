with Ada.Strings.Fixed;

with Defol_Terminal;

with GNAT.IO;

package body Defol.Mapping is

   use Defol_Treemap;

   Max_Height : constant := 24;
   Min_Height : constant := 8;
   --  Of the whole map. The maximum height is used when the actual height of
   --  the terminal is unknown.

   Other_Rows : constant := 27;
   --  Lines for the heading, legend, closing report and shell prompt, so the
   --  whole map remains visible at the end.

   Gap : constant := 2;
   --  Between halves

   package Folder_Maps is new
     Ada.Containers.Ordered_Maps (Item_Ptr, Folder_Ptr, Smaller_Id);

   ---------------
   -- Print_Map --
   ---------------

   procedure Print_Map (Mode  : Defol_Treemap.Modes;
                        Width : Natural := 0)
   is

      Folders     : Folder_Maps.Map;
      First, Last : Folder_Ptr;
      --  Roots, which are the same one when there's only one

      Other_Root  : Item_Ptr := First_Root;

      --------------
      -- Add_Item --
      --------------

      procedure Add_Item (Item : Item_Ptr) is
         Folder : Folder_Ptr;

         ---------
         -- Add --
         ---------

         procedure Add (To : Folder_Ptr) is
         begin
            Add_File (To,
                      Bytes (Data_Size (Item)),
                      Item.Outcome,
                      Skipped => Fate (Item) = Skipped);
         end Add;

      begin
         case Item.Kind is
            when Den.Directory =>
               if Item.Parent = null then
                  Folder := New_Folder (Item.Path);
                  if Item = First_Root then
                     First := Folder;
                  else
                     Last       := Folder;
                     Other_Root := Item;
                  end if;
               else
                  Folder := New_Folder (Den.Simple_Name (Item.Path),
                                        Folders (Item.Parent));
               end if;

               Folders.Insert (Item, Folder);

               if Item.Skipped then
                  Add (Folder); --  Stands for whatever is in it
               end if;

            when others =>
               Add (Folders (Item.Parent));
         end case;
      end Add_Item;

      -----------
      -- Print --
      -----------

      procedure Print (Text : String := "") renames GNAT.IO.Put_Line;
      --  Always print, as the map is an explicitly requested output

      -------------------
      -- Print_Heading --
      -------------------

      procedure Print_Heading (Title  : String;
                               Root   : Item_Ptr;
                               Folder : Folder_Ptr) is
      begin
         Print (Title
                & Printable (Root.Path, Mode)
                & (if Fully_Doomed (Folder)
                   then " (all of it would be deleted)"
                   elsif Fully_Matched (Folder)
                   then " (fully duplicated)"
                   else ""));
      end Print_Heading;

      ---------------
      -- Print_Row --
      ---------------

      procedure Print_Row (Key, Title, Left, Right : String) is
      begin
         --  The key is always one character wide, but may have a different
         --  length due to its encoding or colors.
         Print (Ada.Strings.Fixed.Trim
                (Key & " " & Ada.Strings.Fixed.Head (Title, 24)
                 & Left
                 & (if Single_Root then "" else Right),
                 Ada.Strings.Right));
      end Print_Row;

      ---------------
      -- Print_Row --
      ---------------

      procedure Print_Row (Key, Title : String; Left, Right : Amount) is
      begin
         Print_Row (Key, Title, Image (Left), Image (Right));
      end Print_Row;

      -----------
      -- Scale --
      -----------

      function Scale (Folder : Folder_Ptr; Cells : Bytes) return String
      is (Right ((if Size (Folder) < Cells
                  then "<1 B"
                  else "~" & Image (Size (Folder) / Cells)), Size_Width)
          & (1 .. Files_Width => ' '));

      Columns : constant Widths :=
                  (if Width in Widths
                   then Width
                   else Integer'Max
                     (Widths'First,
                      Integer'Min (Widths'Last, Defol_Terminal.Columns)));
      Rows   : constant Natural := Defol_Terminal.Rows;
      Height : constant Positive :=
                 Integer'Max
                   (Min_Height,
                    Integer'Min
                      (Columns / 3,
                       (if Rows > 0 then Rows - Other_Rows else Max_Height)));

      Half   : constant Positive :=
                 (if Single_Root then Columns else (Columns - Gap) / 2);
      Cells  : constant Bytes := Bytes (Half * Height);

      Map    : Canvas (Columns, Height, Mode);

      Keep   : constant String := "KEEP:   ";
      Target : constant String := "TARGET: ";

   begin
      Items.Iterate (Add_Item'Access);

      Print;

      if Single_Root then
         Last := First;
         Print_Heading ("Map of ", First_Root, First);
      else
         Print_Heading
           ("Left,  " & (if Target_Primary then Target else Keep),
            First_Root, First);
         Print_Heading
           ("Right, " & (if Target_Primary then Keep else Target),
            Other_Root, Last);
         Draw (Map, Last, Columns - Half + 1, 1, Half, Height,
               Align_To => First);
      end if;

      Draw (Map, First, 1, 1, Half, Height);

      for Row in 1 .. Height loop
         Print (Line (Map, Row));
      end loop;

      if not Single_Root then
         Print_Row (" ", "",
                    Right ((if Target_Primary then "TARGET" else "KEEP"),
                           Amount_Width),
                    Right ((if Target_Primary then "KEEP" else "TARGET"),
                           Amount_Width));
      end if;

      for Status in Statuses loop
         if Status /= Linked
           or else Usage (First) (Status).Files > 0
           or else Usage (Last) (Status).Files > 0
         then
            Print_Row (Sample (Status, Mode),
                       (case Status is
                          when Unmatched => "unmatched",
                          when Kept      => "matched, kept",
                          when Linked    => "linked, frees nothing",
                          when Doomed    => "matched, to be deleted"),
                       Usage (First) (Status),
                       Usage (Last) (Status));
         end if;

         if Status = Unmatched
           and then Natural'Max (Skipped (First).Files,
                                 Skipped (Last).Files) > 0
         then
            Print_Row (" ", "  of which skipped",
                       Skipped (First), Skipped (Last));
         end if;
      end loop;
      Print_Row (" ", "total", Total (First), Total (Last));
      Print_Row (" ", "each character",
                 Scale (First, Cells), Scale (Last, Cells));
      Print ("Fully duplicated folders: "
             & Sample_Name ("kept", Kept, Mode) & " "
             & Sample_Name ("to be deleted", Doomed, Mode));
   end Print_Map;

end Defol.Mapping;
