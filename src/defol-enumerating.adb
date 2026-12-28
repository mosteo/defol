with AAA.Strings;

with Ada.Containers.Doubly_Linked_Lists;

with Den;
with Den.Iterators;

with Simple_Logging;

with Stopwatch;

package body Defol.Enumerating is

   use all type Den.Kinds;

   function Is_Version_Control (Name : Den.Path) return Boolean
   is (Name in ".git" | ".hg" | ".svn");
   --  May also be a file: .git is so in submodules and worktrees

   ----------------
   -- Enumerator --
   ----------------

   task type Enumerator;

   ----------------
   -- Enumerator --
   ----------------

   task body Enumerator is

      package Dir_Lists is new Ada.Containers.Doubly_Linked_Lists (Item_Ptr);
      use Dir_Lists;

      subtype LLI is Long_Long_Integer;

      Dirs_Visited : Natural := 0;

      ------------------
      -- Log_Progress --
      ------------------

      procedure Log_Progress is
         Dirs_Total : constant Natural := Enumeration_Stats.Get_Dirs_Found;
      begin
         Logger.Step
           ("Enumerating",
            LLI (Dirs_Visited), LLI (Dirs_Total),
            "[" & Elapsed_Clock & "]"
            & "[dirs:"
            & AAA.Strings.Trim (Dirs_Visited'Image)
            & "/"
            & AAA.Strings.Trim (Dirs_Total'Image)
            & "][files:"
            & AAA.Strings.Trim (Enumeration_Stats.Get_Files_Found'Image)
            & "]");
      end Log_Progress;

      ---------------
      -- Enumerate --
      ---------------

      procedure Enumerate (Dir : Item_Ptr; Local_Queue : in out Dir_Lists.List)
      is
         Path : constant Den.Path := Dir.Path;
         IO_Timer : Stopwatch.Instance;
      begin
         Dirs_Visited := Dirs_Visited + 1;
         Enumeration_Stats.Set_Folder_Count (Dirs_Visited);
         Log_Progress;
         declare
            Contents : constant Den.Iterators.Dir_Iterator
              := Den.Iterators.Iterate (Path);
            Timer : Stopwatch.Instance;
         begin
            IO_Timer.Hold;
            Add_Wait (IO_Timer.Elapsed);

            for Item of Contents loop
               declare
                  Full     : constant Den.Path :=
                    Path & Den.Dir_Separator & Item;
                  New_Item : Item_Ptr;
               begin
                  --  Extra log in case of huge directories to show progress
                  if Timer.Elapsed >= Simple_Logging.Spinner_Period then
                     Log_Progress;
                     Timer.Reset;
                  end if;

                  if Is_Version_Control (Item) then
                     Dir.Is_Repository := True;
                  end if;

                  case Den.Kind (Full) is
                     when Directory =>
                        New_Item := New_Dir (Full, Dir);
                        Items.Add (Full, New_Item);
                        Local_Queue.Append (New_Item);
                        Enumeration_Stats.Increment_Dirs_Found;
                        Log_Progress;
                     when File =>
                        if Defol_File_Ids.Same_File
                          (Defol_File_Ids.Identify (Full), Report_Identity)
                        then
                           Items.Add (Full, New_Report (Full, Dir));
                           Logger.Info ("Ignoring report file: " & Full);
                        else
                           New_Item := New_File (Full, Dir);
                           Items.Add (Full, New_Item);
                           Pending_Items.Add (New_Item);
                           Enumeration_Stats.Increment_Files_Found;
                        end if;
                     when Softlink =>
                        New_Item := New_Link (Full, Dir);
                        Items.Add (Full, New_Item);
                        Pending_Items.Add (New_Item);
                        Pending_Items.Count_Symbolic_Link;
                        Enumeration_Stats.Increment_Files_Found;
                     when Special =>
                        Items.Add (Full, New_Other (Full, Special, Dir));
                        Pending_Items.Count_Special_File;
                        Logger.Warning ("Ignoring special file: " & Full);
                     when Nothing =>
                        Items.Add (Full, New_Other (Full, Nothing, Dir));
                        Pending_Items.Count_Unreadable_File;
                        Logger.Warning
                          ("Dir entry gone or unreadable during enumeration: "
                           & Full);
                  end case;
               end;
            end loop;
         end;
      exception
         when others =>
            Dir.Skipped := True;
            Dir.Is_Repository := True;
            --  It might be one, so better to be conservative
            Logger.Warning ("Cannot enumerate: " & Path);
      end Enumerate;

      Dir : Item_Ptr;
      Local_Queue : Dir_Lists.List;
      IO_Timer : Stopwatch.Instance;

   begin
      Enumeration_Stats.Set_Folder_Count (Dirs_Visited);

      --  Get initial roots from Pending_Dirs
      loop
         IO_Timer.Release;
         Pending_Dirs.Get (Dir);
         IO_Timer.Hold;

         exit when Dir = null;

         --  Process this root tree breadth-first
         Local_Queue.Clear;
         Local_Queue.Append (Dir);

         while not Local_Queue.Is_Empty loop
            Dir := Local_Queue.First_Element;
            Local_Queue.Delete_First;

            Enumerate (Dir, Local_Queue);

            Log_Progress;
         end loop;

         Pending_Dirs.Mark_Done;
      end loop;

      Add_Wait (IO_Timer.Elapsed);
   end Enumerator;

   Enumerator_Task : Enumerator;
   --  Single enumerator task. TODO: spawn when we cross disks?

end Defol.Enumerating;
