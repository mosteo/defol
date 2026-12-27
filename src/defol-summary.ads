generic
package Defol.Summary is

   --  Overview of what would be deleted and what would remain

   procedure Print_Summary (Depth : Positive);
   --  Print to stdout a table for each root where deletions would happen, with
   --  a row per folder up to the given depth. To be used once matching is
   --  complete.

end Defol.Summary;
