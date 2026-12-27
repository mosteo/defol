with AAA.Strings;

with GNAT.IO;

package body Defol.Summary is

   use AAA.Strings;
   use Defol_Treemap;
   use all type Den.Kinds;

   type Tally is array (Fates) of Amount;

   type Row is record
      Dir   : Item_Ptr; --  Null for the files directly in the root
      Tally : Summary.Tally;
   end record;

   package Item_Lists is new
     Ada.Containers.Ordered_Sets (Item_Ptr, Smaller_Id);

   package Row_Maps is new
     Ada.Containers.Ordered_Maps (Item_Ptr, Tally, Smaller_Id);

   Ratio_Width : constant := 7;

   -----------
   -- Total --
   -----------

   function Total (This : Tally) return Amount
   is (This (Matched) + This (Unmatched) + This (Skipped));

   --------------
   -- Precedes --
   --------------

   function Precedes (L, R : Row) return Boolean
   is (if L.Tally (Unmatched).Size /= R.Tally (Unmatched).Size then
          L.Tally (Unmatched).Size > R.Tally (Unmatched).Size
       elsif L.Tally (Unmatched).Files /= R.Tally (Unmatched).Files then
          L.Tally (Unmatched).Files > R.Tally (Unmatched).Files
       elsif L.Dir = null or else R.Dir = null then
          L.Dir = null and then R.Dir /= null
       else
          Earlier_Path (L.Dir, R.Dir));

   package Row_Sets is new Ada.Containers.Ordered_Sets (Row, Precedes);

   -----------
   -- Ratio --
   -----------

   function Ratio (This : Tally) return String is
      All_Of_It : constant Amount := Total (This);
      Percent   : Natural;
   begin
      --  100% is only for folders in which nothing would remain, including
      --  things without data. For the same reason, always round down.

      if All_Of_It.Files > 0 and then This (Matched).Files = All_Of_It.Files
      then
         return "100%";
      elsif All_Of_It.Size = 0 then
         return "-";
      end if;

      Percent := Integer'Min
        (99,
         Integer (Long_Float'Floor
           (Long_Float (This (Matched).Size)
            / Long_Float (All_Of_It.Size) * 100.0)));

      return Trim (Percent'Image) & "%";
   end Ratio;

   ----------------
   -- Print_Root --
   ----------------

   procedure Print_Root (Root : Item_Ptr; Depth : Positive) is

      Rows       : Row_Maps.Map;
      Root_Files : Tally;
      Totals     : Tally;
      Freed      : Bytes := 0; --  By deleting everything matched

      -----------
      -- Count --
      -----------

      procedure Count (Item : Item_Ptr) is

         ---------
         -- Add --
         ---------

         procedure Add (To : in out Tally) is
         begin
            To (Fate (Item)) :=
              To (Fate (Item)) + (Bytes (Data_Size (Item)), Files => 1);
         end Add;

         --------------
         -- Count_In --
         --------------

         function Count_In (Dir : Item_Ptr) return Natural is
            --  Count the item in Dir and all its ancestors below the root.
            --  Returns the depth of Dir.
         begin
            if Dir = Root then
               return 0;
            end if;

            return Level : constant Natural := Count_In (Dir.Parent) + 1 do
               if Level <= Depth then
                  if not Rows.Contains (Dir) then
                     Rows.Insert (Dir, (others => <>));
                  end if;

                  --  Folders by themselves only count if they are unreadable
                  if Item.Kind /= Directory or else Item.Skipped then
                     Add (Rows (Dir));
                  end if;
               end if;
            end return;
         end Count_In;

         Unused : Natural;
      begin
         if Item.Root /= Root then
            return;
         end if;

         if Item.Kind = Directory then
            Unused := Count_In (Item);
         elsif Item /= Root then
            Unused := Count_In (Item.Parent);
         end if;

         if Item.Kind /= Directory or else Item.Skipped then
            Add (Totals);

            if Item.Outcome = Doomed then
               Freed := Freed + Bytes (Data_Size (Item));
            end if;

            if Item = Root
              or else (Item.Parent = Root and then Item.Kind /= Directory)
            then
               Add (Root_Files);
            end if;
         end if;
      end Count;

      -----------
      -- Print --
      -----------

      procedure Print (This : Tally; Name : String) is
      begin
         GNAT.IO.Put_Line
           (Image (Total (This))
            & Image (This (Matched))
            & Image (This (Unmatched))
            & Image (This (Skipped))
            & Right (Ratio (This), Ratio_Width)
            & "  " & Name);
      end Print;

      ---------------
      -- Printable --
      ---------------

      function Printable (Path : String) return String
      is (Printable (Path, ANSI));
      --  Keep any Unicode characters

      ----------
      -- Name --
      ----------

      function Name (Dir : Item_Ptr) return String
      is (if Dir = null
          then "(files)"
          else Printable (Relative_Path (Dir)));

      Sorted : Row_Sets.Set;
   begin
      Items.Iterate (Count'Access);

      for Position in Rows.Iterate loop
         Sorted.Insert ((Row_Maps.Key (Position),
                         Row_Maps.Element (Position)));
      end loop;

      if Total (Root_Files).Files > 0 then
         Sorted.Insert ((null, Root_Files));
      end if;

      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Summary of TARGET: " & Printable (Root.Path));
      GNAT.IO.Put_Line
        (Right ("Total", Amount_Width) & Right ("Matched", Amount_Width)
         & Right ("Unmatched", Amount_Width)
         & Right ("Skipped", Amount_Width));
      for I in 1 .. 4 loop
         GNAT.IO.Put (Right ("size", Size_Width)
                      & Right ("files", Files_Width));
      end loop;
      GNAT.IO.Put_Line (Right ("ratio", Ratio_Width) & "  folder");

      for Row of Sorted loop
         Print (Row.Tally, Name (Row.Dir));
      end loop;

      Print (Totals, "TOTAL");

      GNAT.IO.Put_Line
        ("Exact bytes: total" & Total (Totals).Size'Image
         & ", matched" & Totals (Matched).Size'Image
         & ", unmatched" & Totals (Unmatched).Size'Image
         & ", skipped" & Totals (Skipped).Size'Image
         & ", freed" & Freed'Image);
   end Print_Root;

   -------------------
   -- Print_Summary --
   -------------------

   procedure Print_Summary (Depth : Positive) is

      Roots : Item_Lists.Set; --  In the order of the command line

      --------------
      -- Add_Root --
      --------------

      procedure Add_Root (Item : Item_Ptr) is
      begin
         if Item = Item.Root and then Is_Target (Item) then
            Roots.Insert (Item);
         end if;
      end Add_Root;

   begin
      Items.Iterate (Add_Root'Access);

      for Root of Roots loop
         Print_Root (Root, Depth);
      end loop;
   end Print_Summary;

end Defol.Summary;
