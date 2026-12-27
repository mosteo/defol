pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Hard_Links is

   Data : constant String := "0123456789";

   Linked  : constant String := "LINKED_IN_ANOTHER_TREE dele";
   Matched : constant String := "MATCHED_IN_ANOTHER_TREE dele";

   ----------------
   -- Kept_Links --
   ----------------

   procedure Kept_Links is
      --  Links to files that aren't going to be deleted
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/file", Data);
      Box.Add_File ("target/copy", Data);
      if not Box.Add_Hard_Link ("target/link", "keep/file") then
         return; --  Unsupported
      end if;

      Box.Run ("--summary --map keep target");
      Assert (Box.Reported = 3);
      Assert (Box.Reported ("keep/file", "keep") = 1);
      Assert (Box.Reported ("target/link", Linked) = 1);
      Assert (Box.Reported ("target/copy", Matched) = 1);
      Assert (Box.Printed ("20 B 2 20 B 2 0 B 0 0 B 0 100% TOTAL"));
      Assert (Contains (Box.Output, "freed 10" & ASCII.LF));
      Assert (Contains (Box.Output, "This excludes 1 files"));
      Assert (Box.Printed ("% linked, frees nothing 0 B 0 10 B 1"));
      Assert (Box.Printed ("# matched, to be deleted 0 B 0 10 B 1"));
      Assert (Contains (Box.Output, "all of it would be deleted"));

      Box.Run ("-p --summary keep target");
      Assert (Box.Reported ("keep/file", "LINKED_IN_PRIMARY_TREE dele") = 1);
      Assert (Contains (Box.Output, "freed 0" & ASCII.LF));

      --  A single tree works in the same way

      Box.Run ("--map target");
      Assert (Box.Reported = 2);
      Assert (Box.Reported (Word => "dele") = 1);

      --  Deletion is not affected

      Box.Run ("--delete --dewit keep target");
      Assert (Box.Exists ("keep/file"));
      Assert (not Box.Exists ("target/link"));
      Assert (not Box.Exists ("target/copy"));

      --  Without links there's nothing to say

      Box.Add_File ("target/copy", Data);
      Box.Run ("--map keep target");
      Assert (not Contains (Box.Output, "linked"));
      Assert (not Contains (Box.Output, "hard links"));
   end Kept_Links;

   -------------------
   -- Deleted_Links --
   -------------------

   procedure Deleted_Links is
      --  Files with all links in the target
      Box     : Runs.Sandbox;
      Success : Boolean;
   begin
      Box.Add_File ("keep/a/x", Data);
      Box.Add_File ("keep/b/x", Data);
      Box.Add_File ("target/a/x", Data);
      Box.Add_File ("target/b/other", "not a duplicate");
      if not Box.Add_Hard_Link ("target/b/x", "target/a/x") then
         return; --  Unsupported
      end if;

      Box.Run ("--summary keep target");
      Assert (Box.Reported (Word => Linked) = 1);
      Assert (Box.Reported (Word => Matched) = 1);
      Assert (Contains (Box.Output, "freed 10" & ASCII.LF));

      --  Same, but they are in different match sets

      Box.Run ("--same-path --summary keep target");
      Assert (Box.Reported (Word => "STARTER_IN_PRIMARY_TREE") = 2);
      Assert (Box.Reported (Word => Linked) = 1);
      Assert (Box.Reported (Word => Matched) = 1);
      Assert (Contains (Box.Output, "freed 10" & ASCII.LF));

      --  Once there's another link elsewhere, nothing is freed

      Box.Add_File ("outside/file", "");
      Success := Box.Add_Hard_Link ("outside/link", "target/a/x");
      Assert (Success);
      Box.Run ("--summary keep target");
      Assert (Box.Reported (Word => Linked) = 2);
      Assert (Contains (Box.Output, "freed 0" & ASCII.LF));
   end Deleted_Links;

begin
   Kept_Links;
   Deleted_Links;
end Defol_Tests.Hard_Links;
