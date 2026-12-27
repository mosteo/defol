with Ada.Strings.Fixed;

with Defol_Terminal;

with GNAT.IO;

package body Defol.Mapping is

   use Defol_Treemap;

   Max_Width  : constant := 400;
   Min_Width  : constant := 24;
   Max_Height : constant := 24;
   Min_Height : constant := 8;
   --  Of the whole map. The maximum height is used when the actual height of
   --  the terminal is unknown.

   Other_Rows : constant := 22;
   --  Lines for the heading, legend, closing report and shell prompt, so the
   --  whole map remains visible at the end.

   Gap : constant := 2;
   --  Between halves

   package Folder_Maps is new
     Ada.Containers.Ordered_Maps (Item_Ptr, Folder_Ptr, Smaller_Id);

   ---------------
   -- Print_Map --
   ---------------

   procedure Print_Map (Mode : Defol_Treemap.Modes) is

      Folders     : Folder_Maps.Map;
      First, Last : Folder_Ptr;
      --  Roots, which are the same one when there's only one

      Other_Root  : Item_Ptr := First_Root;

      --------------
      -- Add_Item --
      --------------

      procedure Add_Item (Item : Item_Ptr) is
         Folder : Folder_Ptr;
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

               if Item.Incomplete then
                  Mark_Incomplete (Folder);
               end if;

            when Den.File =>
               Add_File (Folders (Item.Parent),
                         Bytes (Item.Size),
                         Item.Outcome);

            when others =>
               --  Links aren't compared
               Mark_Incomplete (Folders (Item.Parent));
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

      procedure Print_Row (Key           : String;
                           Title         : String;
                           Left, Right   : Bytes;
                           Approximately : Boolean := False)
      is
         function Column (Size : Bytes) return String
         is (Ada.Strings.Fixed.Tail
             ((if not Approximately then Image (Size)
               elsif Size = 0 then "<1 B"
               else "~" & Image (Size)),
              12));
      begin
         --  The key is always one character wide, but may have a different
         --  length due to its encoding or colors.
         Print (Key & " " & Ada.Strings.Fixed.Head (Title, 24)
                & Column (Left)
                & (if Single_Root then "" else Column (Right)));
      end Print_Row;

      Width  : constant Positive :=
                 Integer'Max
                   (Min_Width,
                    Integer'Min (Max_Width, Defol_Terminal.Columns));
      Rows   : constant Natural := Defol_Terminal.Rows;
      Height : constant Positive :=
                 Integer'Max
                   (Min_Height,
                    Integer'Min
                      (Width / 3,
                       (if Rows > 0 then Rows - Other_Rows else Max_Height)));

      Half   : constant Positive :=
                 (if Single_Root then Width else (Width - Gap) / 2);
      Cells  : constant Bytes := Bytes (Half * Height);

      Map    : Canvas (Width, Height, Mode);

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
         Draw (Map, Last, Width - Half + 1, 1, Half, Height);
      end if;

      Draw (Map, First, 1, 1, Half, Height);

      for Row in 1 .. Height loop
         Print (Line (Map, Row));
      end loop;

      for Status in Statuses loop
         Print_Row (Sample (Status, Mode),
                    (case Status is
                       when Unmatched => "unmatched",
                       when Kept      => "matched, kept",
                       when Doomed    => "matched, to be deleted"),
                    Usage (First) (Status),
                    Usage (Last) (Status));
      end loop;
      Print_Row (" ", "total", Size (First), Size (Last));
      Print_Row (" ", "each character",
                 Size (First) / Cells,
                 Size (Last) / Cells,
                 Approximately => True);
      Print ("Fully duplicated folders: "
             & Sample_Name ("kept", Kept, Mode) & " "
             & Sample_Name ("to be deleted", Doomed, Mode));
   end Print_Map;

end Defol.Mapping;
