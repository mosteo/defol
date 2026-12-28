--  with AAA.Strings;

with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Exceptions;

with Simple_Logging;

with Stopwatch;

with System.Multiprocessors;

package body Defol.Matching is

   ----------------
   -- Matcher --
   ----------------

   task type Matcher;
   --  Generate faster than comparators if possible

   ----------------
   -- Matcher --
   ----------------

   task body Matcher is
      First  : Item_Ptr;
      Second : Item_Ptr;
      IO_Timer : Stopwatch.Instance;
   begin
      IO_Timer.Hold;

      --  Wait for enumeration to complete
      Pending_Dirs.Wait_For_Enumeration;

      loop
         IO_Timer.Release;
         Pending_Items.Get (First, Second);
         IO_Timer.Hold; -- Pessimistic, as this counts pair creations

         exit when First = null or else Second = null;

         --  Debug
         Logger.Debug ("Matching: "
                & First.Path & " :: " & Second.Path);

         --  Do the matching here
         if Same_Contents (First, Second) then
            --  TODO: record the matchin their parent dirs pair
            Logger.Debug ("IDENTICAL: " & First.Path & " = " & Second.Path);
            Pending_Items.Register_Match (First, Second);
         end if;

         Pending_Items.Done (First, Second);
         --  Report we're done so we can report matches once a size is
         --  exhausted.

      end loop;

      Add_Wait (IO_Timer.Elapsed);
   exception
      when E : others =>
         Logger.Error ("Matcher died: "
                       & Ada.Exceptions.Exception_Message (E));
      raise;
   end Matcher;

   Effective_Jobs : constant Positive :=
     (if Max_Jobs = 0
      then Positive (System.Multiprocessors.Number_Of_CPUs)
      else Max_Jobs);
   Matchers : array (1 .. Effective_Jobs) of Matcher;

   --------------------
   -- Pair_Generator --
   --------------------

   task Pair_Generator
      with Priority => System.Max_Priority;

   --------------------
   -- Pair_Generator --
   --------------------

   task body Pair_Generator is
      use Item_Sets_By_Size;

      package Sets_By_Key is new Ada.Containers.Indefinite_Ordered_Maps
        (String, Item_Sets_By_Size.Set);

      Group      : Item_Sets_By_Size.Set;
      Cur_Size   : Sizes;
      Item_Count : Natural;
      Done       : Boolean;
      Timer      : Stopwatch.Instance;
      Pair_Count : Natural := 0;

      Hub_1, Hub_2 : Item_Ptr;
      --  Empty files that, between both, can be paired with all others

      --------------
      -- Is_Empty --
      --------------

      function Is_Empty (Item : Item_Ptr) return Boolean is
         --  Verify it by reading the file, which isn't necessary again later
         Unused : Bytes_Ptr;
         Length : Stream_Element_Count;
      begin
         if Item.Kind not in Den.File then
            return False;
         end if;
         Item.Start.Get_Bytes (Unused, Length);
         return Length = 0 and then Item.Start.Status = Read;
      end Is_Empty;

      -----------------
      -- Choose_Hubs --
      -----------------

      procedure Choose_Hubs (Items : Item_Sets_By_Size.Set) is
      begin
         Hub_1 := null;
         Hub_2 := null;

         if Cur_Size > 0
           or else (for all Item of Items =>
                      Name (Item) = Name (Items.First_Element))
         then
            return; --  All pairs are needed, so don't read anything
         end if;

         for Item of Items loop
            if Hub_1 = null then
               if Is_Empty (Item) then
                  Hub_1 := Item;
               end if;
            elsif Should_Match_Pair (Hub_1, Item) and then Is_Empty (Item) then
               Hub_2 := Item;
               exit;
            end if;
         end loop;
      end Choose_Hubs;

      ---------------
      -- Is_Useful --
      ---------------

      function Is_Useful (Item1, Item2 : Item_Ptr) return Boolean
      is (Cur_Size > 0
          or else Item1 in Hub_1 | Hub_2
          or else Item2 in Hub_1 | Hub_2
          or else Name (Item1) = Name (Item2));
      --  Empty files are all identical and there may be many, so pairing them
      --  with the hubs is enough to have them all in the same match set. Two
      --  files with the same name are needed too, for the overlap of folders.

      --------------
      -- Try_Pair --
      --------------

      procedure Try_Pair (Item1, Item2 : Item_Ptr;
                          Count, Total : Natural)
      is
         --  Count and Total are for progress on the first item in the pairs
      begin
         if Is_Useful (Item1, Item2)
           and then Should_Match_Pair (Item1, Item2)
         then
            Pending_Items.Add_Pair (Item1, Item2);
            Pair_Count := Pair_Count + 1;
         end if;

         if Timer.Elapsed >= Simple_Logging.Spinner_Period then
            Pending_Items.Progress (Count, Total);
            Timer.Reset;
         end if;
      end Try_Pair;

      ------------------------
      -- Generate_All_Pairs --
      ------------------------

      procedure Generate_All_Pairs (Items : Item_Sets_By_Size.Set) is
         Cursor1, Cursor2 : Item_Sets_By_Size.Cursor;
         Count1           : Natural := 0;
      begin
         Cursor1 := Items.First;
         while Has_Element (Cursor1) loop
            Count1  := Count1 + 1;
            Cursor2 := Next (Cursor1);
            while Has_Element (Cursor2) loop
               Try_Pair (Element (Cursor1), Element (Cursor2),
                         Count1, Natural (Items.Length));
               Cursor2 := Next (Cursor2);
            end loop;
            Cursor1 := Next (Cursor1);
         end loop;
      end Generate_All_Pairs;

      ----------------------------
      -- Generate_Primary_Pairs --
      ----------------------------

      procedure Generate_Primary_Pairs (Items : Item_Sets_By_Size.Set) is
         --  Only cross-root pairs (primary x other) are valid. Split the items
         --  into two halves to avoid generating intra-root pairs that would
         --  just be discarded by Should_Match_Pair.
         Primary_Group : Item_Sets_By_Size.Set;
         Other_Group   : Item_Sets_By_Size.Set;
         Count1        : Natural := 0;
      begin
         for Item of Items loop
            if Item.Root = First_Root then
               Primary_Group.Insert (Item);
            else
               Other_Group.Insert (Item);
            end if;
         end loop;

         for Item1 of Primary_Group loop
            Count1 := Count1 + 1;
            for Item2 of Other_Group loop
               Try_Pair (Item1, Item2,
                         Count1, Natural (Primary_Group.Length));
            end loop;
         end loop;
      end Generate_Primary_Pairs;

      ------------------
      -- Split_By_Key --
      ------------------

      function Split_By_Key (Items : Item_Sets_By_Size.Set)
                             return Sets_By_Key.Map
      is
         Position : Sets_By_Key.Cursor;
         Inserted : Boolean;
      begin
         return Result : Sets_By_Key.Map do
            for Item of Items loop
               Result.Insert (Pairing_Key (Item),
                              Item_Sets_By_Size.Empty_Set,
                              Position, Inserted);
               Result.Reference (Position).Insert (Item);
            end loop;
         end return;
      end Split_By_Key;

   begin
      --  Wait for all enumerators to finish before touching Items
      Pending_Dirs.Wait_For_Enumeration;

      loop
         Pending_Items.Take_Next_Size_Group
           (Group, Cur_Size, Item_Count, Done);
         exit when Done;

         --  For singletons there are no pairs possible. Items.Is_Empty check
         --  will eventually cause Done=True on the next call.

         if Item_Count > 1 then
            Pending_Items.Begin_Size_Group (Cur_Size);

            for Candidates of Split_By_Key (Group) loop
               Choose_Hubs (Candidates);
               if not Match_Family and then not Match_Outsiders then
                  Generate_Primary_Pairs (Candidates);
               else
                  Generate_All_Pairs (Candidates);
               end if;
            end loop;

            Pending_Items.End_Size_Group (Cur_Size);
         end if;
      end loop;

      Logger.Completed ("Generated" & Pair_Count'Image & " file pairs");

      Pending_Items.Generator_Done;
   exception
      when E : others =>
         Logger.Error ("Pair_Generator died: "
                       & Ada.Exceptions.Exception_Message (E));
         Pending_Items.Generator_Done;
         raise;
   end Pair_Generator;

end Defol.Matching;
