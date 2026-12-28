pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Report is

   Other : constant String := "out.txt";

   Box : Runs.Sandbox;

   --------------
   -- Rejected --
   --------------

   function Rejected (Arguments : String) return Boolean
   is (Box.Run (Arguments) = 1);

begin
   Box.Add_File ("keep/x", "0123456789");
   Box.Add_File ("target/x", "0123456789");
   Box.Add_File ("target/y", "only here");

   --  Default name

   Box.Run ("keep target");
   Assert (Box.Reported = 2);
   Assert (Contains (Box.Output, "Report written to defol_report.txt."));

   --  Another name

   Box.Add_File (Other, "previous contents");
   Box.Run ("--report out.txt keep target");
   Assert (not Box.Exists (Runs.Default_Report));
   Assert (Box.Reported (File => Other) = 2);
   Assert (Box.Reported ("target/x", "dele", File => Other) = 1);
   Assert (Contains (Box.Output, "Report written to out.txt."));

   --  It is overwritten even if there is nothing to report

   Box.Run ("--report out.txt -m 1000 keep target");
   Assert (Box.Exists (Other));
   Assert (Box.Reported (File => Other) = 0);

   --  Errors in the arguments must not overwrite it, nor delete anything

   Box.Run ("--report out.txt keep target");
   Assert (Rejected ("--report out.txt --no-report keep target"));
   Assert (Rejected ("--report out.txt -p keep"));
   Assert (Rejected ("--report out.txt --match-outsiders keep"));
   Assert (Rejected ("--report out.txt --dewit keep target"));
   Assert (Box.Reported (File => Other) = 2);
   Assert (Rejected ("--report keep/x keep/x target/x"));
   Assert (Rejected ("--report keep keep target"));
   Assert (Rejected ("--report no/out.txt --delete --dewit keep target"));
   Assert (Box.Exists ("target/x"));
   Box.Run ("keep target");
   Assert (Box.Reported ("keep/x", "keep") = 1);

   --  Within the folders to compare it is skipped, even with the same contents
   --  as another file.

   Box.Add_File ("keep/report", "0123456789");
   Box.Run ("--report target/report --summary --list-unmatched keep target");
   Assert (Box.Reported ("keep/report", "keep", "target/report") = 1);
   Assert (Box.Reported ("target/report",
                         "SKIPPED_IN_ANOTHER_TREE",
                         "target/report") = 1);
   Assert (Box.Printed ("19 B 3 10 B 1 9 B 1 0 B 1 52% TOTAL"));
   Box.Run ("--report target/report --delete --dewit keep target");
   Assert (Box.Exists ("target/report"));
   Assert (not Box.Exists ("target/x"));

   --  Without report

   Box.Add_File ("target/x", "0123456789");
   Box.Run ("--no-report --verbose keep target");
   Assert (not Box.Exists (Runs.Default_Report));
   Assert (Contains (Box.Output, "MATCHED_IN_ANOTHER_TREE dele"));
   Assert (not Contains (Box.Output, "Report written"));
   Assert (Rejected ("--no-report --list-unmatched keep target"));

   --  Cleanup

   Box.Add_File ("old/defol_report.txt", "");
   Box.Run ("--cleanup --report out.txt keep target");
   Assert (not Box.Exists ("old/defol_report.txt"));
   Assert (Box.Reported (File => Other) > 0);
   Assert (Contains (Box.Output, "Report written to out.txt."));

   Box.Add_File ("old/defol_report.txt", "");
   Box.Add_File ("new/defol_report.txt", "");
   Box.Run ("--cleanup --report new/defol_report.txt keep target");
   Assert (not Box.Exists ("old/defol_report.txt"));
   Assert (Box.Reported (File => "new/defol_report.txt") > 0);

   Box.Run ("--cleanup keep target");
   Assert (not Box.Exists (Runs.Default_Report));
   Assert (not Box.Exists ("new/defol_report.txt"));

   Box.Add_File ("old/defol_report.txt", "");
   Box.Run ("--cleanup --no-report keep target");
   Assert (not Box.Exists ("old/defol_report.txt"));
end Defol_Tests.Report;
