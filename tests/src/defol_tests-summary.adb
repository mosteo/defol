pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

with Den.FS;

procedure Defol_Tests.Summary is

   Box : Runs.Sandbox;

   Header : constant String :=
     "size files size files size files size files ratio folder";

   Unmatched : constant String := "UNMATCHED_IN_ANOTHER_TREE";
   Skipped   : constant String := "SKIPPED_IN_ANOTHER_TREE";

   ------------------
   -- Assert_Order --
   ------------------

   procedure Assert_Order (First, Second : String) is
      Found : Boolean := False;
   begin
      for Line of Vector'(Split (Box.Output, ASCII.LF)) loop
         if Has_Suffix (Trim (Line), "  " & First) then
            Found := True;
         elsif Has_Suffix (Trim (Line), "  " & Second) then
            Assert (Found, "Wrong order: " & First & " after " & Second);
            return;
         end if;
      end loop;
      raise Program_Error with "Missing: " & Second;
   end Assert_Order;

begin
   Box.Add_File ("keep/one", "0123456789");
   Box.Add_File ("keep/two", "matched");
   Box.Add_File ("target/small/one", "0123456789");
   Box.Add_File ("target/small/new", "9876543210");
   Box.Add_File ("target/big/deep/one", "0123456789");
   Box.Add_File ("target/big/deep/new", "something without a match");
   Box.Add_File ("target/big/empty", "");
   Box.Add_File ("target/full/two", "matched");
   Box.Add_File ("target/new", "abc");

   --  Default depth, totals and order

   Box.Run ("-q --summary keep target");
   Assert (Box.Printed (Header));
   Assert (Box.Printed ("35 B 3 10 B 1 25 B 1 0 B 1 28% big"));
   Assert (Box.Printed ("20 B 2 10 B 1 10 B 1 0 B 0 50% small"));
   Assert (Box.Printed ("3 B 1 0 B 0 3 B 1 0 B 0 0% (files)"));
   Assert (Box.Printed ("7 B 1 7 B 1 0 B 0 0 B 0 100% full"));
   Assert (Box.Printed ("65 B 7 27 B 3 38 B 3 0 B 1 41% TOTAL"));
   Assert (Box.Printed
           ("Exact bytes: total 65, matched 27, unmatched 38, skipped 0,"
            & " freed 27"));
   Assert (not Contains (Box.Output, "deep"));
   Assert_Order ("big", "small");
   Assert_Order ("small", "(files)");
   Assert_Order ("(files)", "full");
   Assert_Order ("full", "TOTAL");
   Assert (Box.Reported (Word => Unmatched) = 0);
   Assert (Box.Reported (Word => Skipped) = 0);

   --  More depth. Totals don't change.

   Box.Run ("--summary --summary-depth 2 keep target");
   Assert (Contains (Box.Output, "deep"));
   Assert (Box.Printed ("35 B 3 10 B 1 25 B 1 0 B 1 28% big"));
   Assert (Box.Printed ("65 B 7 27 B 3 38 B 3 0 B 1 41% TOTAL"));

   --  Files out of size limits are skipped, not unmatched

   Box.Run ("--summary -m 5 -M 20 --list-unmatched keep target");
   Assert (Box.Printed ("35 B 3 10 B 1 0 B 0 25 B 2 28% big"));
   Assert (Box.Printed ("65 B 7 27 B 3 10 B 1 28 B 3 41% TOTAL"));
   Assert (Box.Reported (Word => Unmatched) = 1);
   Assert (Box.Reported (Word => Skipped) = 3);

   --  The list agrees with the summary and each file is there only once

   Box.Run ("--list-unmatched keep target");
   Assert (not Box.Printed (Header));
   Assert (Box.Reported (Word => "dele") = 3);
   Assert (Box.Reported (Word => Unmatched) = 3);
   Assert (Box.Reported (Word => Skipped) = 1);
   Assert (Box.Reported ("target/new", Unmatched) = 1);
   Assert (Box.Reported ("target/small/new", Unmatched) = 1);
   Assert (Box.Reported ("target/big/deep/new", Unmatched) = 1);
   Assert (Box.Reported ("target/big/deep/new", "keep") = 1);
   Assert (Box.Reported ("target/big/empty", Skipped) = 1);
   Assert (Box.Reported ("keep/one") = 1);

   --  With reversed roles, the other tree is the interesting one

   Box.Add_File ("keep/other", "only here");
   Box.Run ("-p --summary --list-unmatched keep target");
   Assert (Box.Printed ("26 B 3 17 B 2 9 B 1 0 B 0 65% TOTAL"));
   Assert (Box.Reported ("keep/other", "UNMATCHED_IN_PRIMARY_TREE") = 1);
   Assert (Box.Reported ("target/new") = 0);

   --  Several targets. With outsiders, a file that has a copy only in other
   --  target tree is kept, so it's not matched for our purposes, and there's
   --  no need to list it again.

   Box.Add_File ("third/new", "abc");
   Box.Run ("-o --summary --list-unmatched keep target third");
   Assert (Box.Printed ("65 B 7 27 B 3 38 B 3 0 B 1 41% TOTAL"));
   Assert (Box.Printed ("3 B 1 3 B 1 0 B 0 0 B 0 100% TOTAL"));
   Assert (Box.Reported ("target/new") = 1);
   Assert (Box.Reported ("target/new", "keep") = 1);
   Assert (Box.Reported ("third/new", "dele") = 1);

   --  A file as target

   Box.Run ("--summary keep target/small/one");
   Assert (Box.Printed ("10 B 1 10 B 1 0 B 0 0 B 0 100% (files)"));
   Assert (Box.Printed ("10 B 1 10 B 1 0 B 0 0 B 0 100% TOTAL"));

   --  Nothing at all

   Box.Add_File ("void/empty", "");
   Box.Run ("--summary --list-unmatched keep void");
   Assert (Box.Printed ("0 B 1 0 B 0 0 B 0 0 B 1 - TOTAL"));
   Assert (Box.Reported = 1);

   --  Links are skipped too

   if Den.Dir_Separator = '/' then
      Den.FS.Link (From => "target/full/link", Target => "two");
      Box.Run ("--summary --list-unmatched keep target");
      Assert (Box.Printed ("7 B 2 7 B 1 0 B 0 0 B 1 99% full"));
      Assert (Box.Reported ("target/full/link", Skipped) = 1);
   end if;

   --  Invalid uses

   Assert (Box.Run ("--summary keep") = 1);
   Assert (Contains (Box.Output, "requires multiple roots"));
   Assert (Box.Run ("--list-unmatched keep") = 1);
   Assert (Box.Run ("--summary --summary-depth 0 keep target") = 1);
end Defol_Tests.Summary;
