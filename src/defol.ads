with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Multisets;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;
with Ada.Directories;
with Ada.Streams; use Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;

with Defol_File_Ids;
with Defol_Treemap;

with Den;

with GNAT.OS_Lib;
with GNAT.SHA512;

generic
   SMALL : Positive := 512;
   --  Files under this size are not hashed but fully read
   --  TODO: make it configurable via env var for testing with small files

   Min_Overlap_Size  : Positive := 1024 * 1024;
   --  Dirs with overlap below this size are not shown

   Min_Overlap_Ratio : Float := 0.5;
   --  Overlapping dirs that don't reach this ratio aren't reported

   Min_Size : Natural := 1;
   --  Files below this size are not considered for matching

   Max_Size : Natural := 0;
   --  Files above this size are not considered for matching (0 = no limit)

   Namesake : Boolean := False;
   --  When true, only pair files with the same name

   Same_Path : Boolean := False;
   --  When true, only pair files with the same path relative to their roots.
   --  Takes precedence over Namesake, as it is stricter.

   Match_Family : Boolean := False;
   --  When true, match files under the same root

   Match_Outsiders : Boolean := False;
   --  In multi-root mode, allow pairings without a file in the primary tree

   Delete_Files_Mode : Boolean := False;
   --  When true, delete duplicate files (dry-run unless Dewit_Mode)

   Delete_Dirs_Mode : Boolean := False;
   --  When true, delete duplicate dirs (dry-run unless Dewit_Mode)

   Dewit_Mode : Boolean := False;
   --  When true, actually perform deletions

   Target_Primary : Boolean := False;
   --  When true, reverse targeting: delete files in primary tree,
   --  keep files in other trees. Incompatible with single root mode.

   Atomic_Repos : Boolean := False;
   --  When true, nothing is deleted in a repository unless all of it would be.
   --  Reporting and deletions wait until matching is complete.

   Max_Jobs : Natural := 0;
   --  Maximum number of matcher tasks (0 = use all CPUs)

   Write_Report : Boolean := True;
   --  When false, there won't be any report file

   Mark_Older : Boolean := False;
   --  When true, the report has an extra line for each file to be deleted
   --  that is older than all copies to be kept.

   Report_Path : String := "";
   --  Where to write the report, instead of using the default name in the
   --  current directory. In that case, Open_Report_File must be called before
   --  adding any root.
package Defol with Elaborate_Body is

   pragma Warnings (Off, Max_Jobs);
   --  Only used in the Matching child, so it would be reported as unused

   type Match_Modes is (Match_Files,    -- Files independently
                        Match_Folders); -- Folders as a whole

   type Match_Kinds is (Unknown,
                        Starter_In_Primary_Tree,
                        Sibling_In_Primary_Tree,
                        Matched_In_Primary_Tree,
                        Linked_In_Primary_Tree,
                        Starter_In_Another_Tree,
                        Sibling_In_Another_Tree,
                        Matched_In_Another_Tree,
                        Linked_In_Another_Tree,
                        Unmatched_In_Primary_Tree,
                        Unmatched_In_Another_Tree,
                        Skipped_In_Primary_Tree,
                        Skipped_In_Another_Tree,
                        Older_In_Primary_Tree,
                        Older_In_Another_Tree);

   subtype Older_Kinds is Match_Kinds
     range Older_In_Primary_Tree .. Older_In_Another_Tree;

   --  Match_Kind applies per file of match, so some of those are exclusive:
   --  there can only be one starter, be it in primary tree or not. This way we
   --  can know if an original exists in the primary tree. Siblings are in the
   --  same folder as the starter, matched are in any other place. Linked are
   --  those whose deletion wouldn't free any space, because of other hard
   --  links to the same data that would remain, no matter where they are.
   --  Unmatched and skipped files are not part of any match, and are reported
   --  only on demand. The older kinds are also on demand, and in addition to
   --  the one that the file already has.

   --  If the objective is to delete duplicates, starters should never be
   --  deleted.

   --  CONFIGURATION

   --  TYPES

   subtype UString is Ada.Strings.Unbounded.Unbounded_String;

   type Item;

   type Item_Ptr is access Item;

   function Earlier_Path (L, R : Item_Ptr) return Boolean;

   subtype Sizes is Ada.Directories.File_Size;
   use type Sizes;

   type Dec is delta 0.01 range 0.0 .. 999_999_999.99;

   type Overlap_Ratio is delta 0.00001 range 0.0 .. 1.0;

   Min_Overlap_Ratio_Fixed : constant Overlap_Ratio :=
     Overlap_Ratio (Min_Overlap_Ratio);

   function To_GB (S : Sizes) return String;
   --  Convert size in bytes to GB string representation

   function Image (S : Sizes) return String
   is (Defol_Treemap.Image (Defol_Treemap.Bytes (S)));
   --  With the most appropriate unit

   function Elapsed_Clock return String;
   --  Elapsed time as e.g. 42" or 1'05" (minutes omitted when 0)

   type Hash_Status is (Unread, Read, Unreadable);

   subtype Hash_Buffer is GNAT.SHA512.Binary_Message_Digest;

   type Hash_Ptr is access all Hash_Buffer;

   protected type Lazy_Hash (Parent : access Item) is
      procedure Get_Hash (Hash   : out Hash_Ptr;
                          Status : out Hash_Status);
   private
      State    : Hash_Status := Unread;
      Digest   : aliased Hash_Buffer;
   end Lazy_Hash;

   function Same (L, R : in out Lazy_Hash) return Boolean;

   type Sides is (Beginning, Ending);

   type Byte_Status is (Unread, Read, Unreadable);

   subtype Bytes_Buffer is
     Stream_Element_Array (1 .. Stream_Element_Offset (SMALL));

   type Bytes_Ptr is access all Bytes_Buffer;

   protected type Lazy_Bytes (Parent : access Item; Side : Sides) is
      procedure Get_Bytes (Bytes  : out Bytes_Ptr;
                           Length : out Stream_Element_Count);

      function Status return Byte_Status;
   private
      State  : Byte_Status := Unread;
      Len    : Stream_Element_Count range 0 .. Stream_Element_Count (SMALL);
      Buffer : aliased Bytes_Buffer;
   end Lazy_Bytes;

   function Same (L, R : in out Lazy_Bytes) return Boolean;

   type Item (Len : Positive) is limited record
      Id      : Positive;
      Kind    : Den.Kinds;
      Path    : Den.Path (1 .. Len);

      Name_Length : Natural;
      --  Of the last part of the path. Kept because names are compared for
      --  every pair of files, and splitting the path is slow.

      Size    : Sizes;
      Start   : Lazy_Bytes (Item'Access, Beginning);
      Ending  : Lazy_Bytes (Item'Access, Defol.Ending);
      Hash    : Lazy_Hash (Item'Access);
      Parent  : Item_Ptr; --  Parent directory (if any)
      Root    : Item_Ptr; --  Top-level folder of a tree

      Outcome : Defol_Treemap.Statuses := Defol_Treemap.Unmatched;
      --  For files, set when their match set is reported

      Identity : Defol_File_Ids.Identity;
      --  Only for files and folders

      Has_Aliases : Boolean := False;
      --  For folders that can be reached through several paths (because of
      --  bind mounts or similar). Deleting a file in them would delete it in
      --  all of those paths, so nothing should be deleted.

      Is_Repository : Boolean := False;
      --  For folders with version control data, wherever they are

      Is_Spared : Boolean := False;
      --  For topmost repositories in which nothing is to be deleted because
      --  some file would remain, and for the folders that contain them.

      Skipped : Boolean := False;
      --  True if not compared: files out of size limits or unreadable, links,
      --  special files, and folders that could not be enumerated.
   end record;

   function Same_Contents (L, R : Item_Ptr) return Boolean;

   function Smaller_Id (L, R : Item_Ptr) return Boolean is (L.Id < R.Id);

   function New_Dir (Path : Den.Path; Parent : Item_Ptr) return Item_Ptr;

   function New_File (Path : Den.Path; Parent : Item_Ptr) return Item_Ptr;

   function New_Link (Path : Den.Path; Parent : Item_Ptr) return Item_Ptr;

   function New_Report (Path : Den.Path; Parent : Item_Ptr) return Item_Ptr;
   --  The report being written, whose contents and size are irrelevant

   function New_Other (Path   : Den.Path;
                       Kind   : Den.Kinds;
                       Parent : Item_Ptr) return Item_Ptr;
   --  For special files and those that can't be identified

   function Data_Size (Item : Item_Ptr) return Sizes;
   --  The size for files, and 0 for anything else

   function Name (Item : Item_Ptr) return String;
   --  Last part of its path

   function Relative_Path (Item : Item_Ptr) return String;
   --  Path relative to its root; empty for the root itself

   type Fates is (Matched,   -- It would be deleted
                  Unmatched, -- It would remain
                  Skipped);  -- It would remain, but it was not compared

   function Fate (Item : Item_Ptr) return Fates;
   --  To be used once matching is complete

   function Repository (Item : Item_Ptr) return Item_Ptr;
   --  The topmost repository that is, or contains, the item. Null if none. To
   --  be used once enumeration is complete.

   function Is_Target (Item : Item_Ptr) return Boolean;
   --  True if it is in a tree where deletions happen, with multiple roots

   function Larger (L, R : Item_Ptr) return Boolean;

   package Item_Sets_By_Size is new
     Ada.Containers.Indefinite_Ordered_Multisets (Item_Ptr, "<" => Larger);

   package Item_Sets is new
     Ada.Containers.Indefinite_Ordered_Sets (Item_Ptr, Earlier_Path);
   --  It's important this uses Earlier_Path so matches are deterministic

   package Path_Sets is new
     Ada.Containers.Indefinite_Ordered_Sets (Den.Path);

   package Path_To_Item_Maps is new
     Ada.Containers.Indefinite_Ordered_Maps (Den.Path, Item_Ptr);

   ------------------
   -- Pending_Dirs --
   ------------------

   protected Pending_Dirs is

      procedure Add (Dir : Item_Ptr) with
        Pre => Dir.Kind in Den.Kinds'(Den.Directory);

      entry Get (Dir : out Item_Ptr);
      --  When no more dirs, Dir will be null

      procedure Mark_Done;
      --  Used by workers that signal they aren't doing anything (for orderly
      --  termination).

      entry Wait_For_Enumeration;
      --  Will proceed once enumeration is complete

      function Folder_Count return Natural;

      function Busy_Count return Natural;

   private

      Dirs : Item_Sets.Set;

      Total : Natural := 0;
      Given : Natural := 0;

      Busy  : Natural := 1;
      --  Must start at 1 to allow the main task to add the first dir without
      --  letting matchers proceed before enumeration is done.

   end Pending_Dirs;

   protected type Enumeration_Statistics is
      procedure Set_Folder_Count (Count : Natural);
      function Get_Folder_Count return Natural;

      procedure Increment_Dirs_Found;
      --  Increment when a new directory is discovered

      function Get_Dirs_Found return Natural;
      --  Get total directories found (including roots)

      procedure Increment_Files_Found;
      --  Increment when a new file or symlink is discovered

      function Get_Files_Found return Natural;
      --  Get total files (and symlinks) found during enumeration
   private
      Folder_Count : Natural := 0;
      Dirs_Found   : Natural := 0;
      Files_Found  : Natural := 0;
   end Enumeration_Statistics;

   Enumeration_Stats : Enumeration_Statistics;

   protected Savings_Stats is
      procedure Add_Bytes_Read  (N : Sizes);
      procedure Add_Bytes_Total (N : Sizes);
      function Get_Bytes_Read  return Sizes;
      function Get_Bytes_Total return Sizes;
   private
      Bytes_Read  : Sizes := 0;
      Bytes_Total : Sizes := 0;
   end Savings_Stats;

   function Enumerated_Folder_Count return Natural;
   --  Returns the actual number of folders enumerated

   package Size_Counters is new
     Ada.Containers.Ordered_Maps
       (Sizes, Natural, Ada.Directories."<");

   type Pair is record
      First  : Item_Ptr;
      Second : Item_Ptr;
   end record;

   package Pair_Lists is new
     Ada.Containers.Doubly_Linked_Lists (Pair);

   --  Types to keep track of matching sets of files

   type Match is limited record
      Members : Item_Sets.Set;
   end record;

   type Match_Ptr is access all Match;

   package Id_Match_Maps is new
     Ada.Containers.Ordered_Maps (Item_Ptr, Match_Ptr, Smaller_Id);

   package Match_Lists is new
     Ada.Containers.Doubly_Linked_Lists (Match_Ptr);

   --  Types to keep track of hard links

   package Id_Item_Maps is new
     Ada.Containers.Ordered_Maps
       (Defol_File_Ids.Identity, Item_Ptr, Defol_File_Ids.Precedes);

   package Id_Counters is new
     Ada.Containers.Ordered_Maps
       (Defol_File_Ids.Identity, Natural, Defol_File_Ids.Precedes);

   procedure Count_Link (Counters : in out Id_Counters.Map; Item : Item_Ptr);
   --  Count that the item is going to be deleted

   function Frees_Data (Counters : in out Id_Counters.Map;
                        Item     : Item_Ptr) return Boolean;
   --  True if the data is freed once all counted items are deleted. If there
   --  are several links to it, only the first one asked about will say so.

   --  Types to keep track of folder overlaps

   type Overlapping_Dirs is record
      Dir_1, Dir_2 : Item_Ptr;
   end record with
     Predicate =>
       Dir_1.Kind in Den.Kinds'(Den.Directory)
       and then Dir_2.Kind in Den.Kinds'(Den.Directory)
       and then (Dir_1 = Dir_2 or else Smaller_Id (Dir_1, Dir_2));

   type Overlapping_Items is tagged limited record
      Dir_1, Dir_2 : Item_Ptr;
      --  In case it comes in handy later. These are the dirs that overlap.

      Dir_1_Overlap,
      Dir_2_Overlap : Sizes := 0;
      --  Sizes in each overlapping dir that are duplicating data in the
      --  other dir.

      Counted_Items : Item_Sets.Set;
      --  Items whose size has already been added. We don't need to
      --  discriminate in which dir they are, as the can't be in both.
      --  Each item counts only towards its parent overlap.
   end record;

   function Dir_1_Overlap_Ratio
     (Overlap : Overlapping_Items) return Overlap_Ratio;
   --  Returns the overlap ratio for Dir_1

   function Dir_2_Overlap_Ratio
     (Overlap : Overlapping_Items) return Overlap_Ratio;
   --  Returns the overlap ratio for Dir_2

   function Largest_Overlap_Ratio
     (Overlap : Overlapping_Items) return Overlap_Ratio;
   --  Returns the maximum overlap ratio of the two directories

   type Overlapping_Items_Ptr is access all Overlapping_Items;

   function Precedes (L, R : Overlapping_Dirs) return Boolean;
   --  No actual real meaning, just to have ordered sets

   function Larger (L, R : Overlapping_Items_Ptr) return Boolean;
   --  L should be shown before R in listings. Our current criteria is the
   --  amount of overlap times the overlap ratio for the highest of the two
   --  overlapping dirs. This should favor large dirs with large overlaps.

   package Overlap_Sets is new
     Ada.Containers.Ordered_Sets (Overlapping_Items_Ptr, Larger);
   --  We will use these to sort dirs before reporting

   function New_Overlap (Dir_1, Dir_2 : Item_Ptr) return Overlapping_Dirs with
     Pre => Dir_1.Kind in Den.Kinds'(Den.Directory)
            and then Dir_2.Kind in Den.Kinds'(Den.Directory);

   package Overlap_Maps is new
     Ada.Containers.Ordered_Maps
       (Overlapping_Dirs, Overlapping_Items_Ptr, Precedes);

   package String_Vectors is new
     Ada.Containers.Indefinite_Vectors (Positive, String);

   package String_Lists is new
     Ada.Containers.Indefinite_Doubly_Linked_Lists (String);

   -------------------
   -- Pending_Items --
   -------------------

   protected Pending_Items is

      procedure Add (Item : Item_Ptr);

      entry Get (First, Second : out Item_Ptr);
      --  Both will be null when there's no more items to process.
      --  Blocks when the pair list is empty but generation is not yet
      --  complete.

      procedure Take_Next_Size_Group
        (Group      : out Item_Sets_By_Size.Set;
         Size       : out Sizes;
         Item_Count : out Natural;
         Done       : out Boolean);
      --  Called by Pair_Generator. Pops all items of the largest size out of
      --  Items into Group. Sets Done=True (and Group empty) when Items is
      --  exhausted.

      procedure Begin_Size_Group (Size : Sizes);
      --  Called by Pair_Generator before generating pairs for a size group.
      --  Marks the size as "generation in progress" so Done does not fire
      --  Report_Matches prematurely while more pairs may still be added.

      procedure Add_Pair (Item1, Item2 : Item_Ptr);
      --  Called by Pair_Generator for each valid pair as it is produced.
      --  Appends to the work queue immediately, unblocking waiting matchers.

      procedure End_Size_Group (Size : Sizes);
      --  Called by Pair_Generator after all pairs for a size are added.
      --  Clears the "generation in progress" flag for this size. Any match
      --  reporting for the size is performed later by the normal sweeping
      --  logic once all dispatched pairs have completed.

      procedure Generator_Done;
      --  Called once by Pair_Generator when all size groups are exhausted.
      --  Releases any matchers blocked in Get.

      procedure Done (First, Second : Item_Ptr);
      --  Matchers report after completion, so we can be sure when a match can
      --  be reported.

      procedure Register_Match (First, Second : Item_Ptr);

      procedure Report_Remaining;
      --  Report the files in target trees that aren't part of any match

      procedure Open_Report_File (Success : out Boolean);
      --  Overwrites any previous one. It isn't necessary with the default
      --  name, as that one is created only when there's something to write.

      procedure Finalize_Report_File;
      --  Closes the report file if open

      procedure Print_Closing_Report (Cleanup : Boolean);
      --  Prints the closing summary report

      procedure Count_Symbolic_Link;
      --  Increment symbolic links counter

      procedure Count_Special_File;
      --  Increment special files counter

      procedure Count_Unreadable_File;
      --  Increment unreadable files counter

      procedure Debug;
      --  Lists all paths, their kind and their size

      entry Wait_For_Matching;
      --  Proceeds when matching completed

      function Busy_Count return Natural;

      function Deletion_Queue_Length return Natural;
      --  Returns the current length of the deletion queue

      procedure Iterate_Matches
        (Process : not null access procedure (Match : Match_Ptr));
      --  Iterate over all matches and call Process for each one

      procedure Iterate_Overlaps
        (Process : not null access procedure
           (Overlap : Overlapping_Items_Ptr));
      --  Iterate over all directory overlaps and call Process for each one

      entry Dequeue_For_Deletion (Path : out UString);
      --  Get next path to delete (blocks until available or shutdown)

      procedure Shutdown_Deletion_Queue;
      --  Signal deletion queue shutdown

      procedure Report_Deletion (Kind : Den.Kinds)
        with Pre => Kind in Den.File | Den.Directory;
      --  Count something that has been deleted, or would have been

      procedure Report_Deletion_Error (Path : Den.Path; Error_Msg : String);
      --  Take note of something that couldn't be deleted

      procedure Enqueue_Files_For_Deletion
        (Match : Match_Ptr);
      --  Enqueue duplicate files from a single match group for deletion

      procedure Process_Folder_Deletions;
      --  Process folder deletions after all matching is complete

      procedure Report_Deletion_Summary;
      --  Report the deletion summary (files and folders)

      procedure Report_Deletion_Errors;
      --  Say what couldn't be deleted, if anything

      function Candidates_Found return Natural;
      --  Cadidates_Count getter

      function Files_Deleted return Natural;
      --  Files_Deleted_Count getter

      function Folders_Deleted return Natural;
      --  Folders_Deleted_Count getter

      function Deletion_Errors_Count return Natural;
      --  Deletion_Errors.Length getter

      procedure Progress (Generator_Count : Natural := 0;
                          Generator_Total : Natural := 0);
      --  Show the current progress. It's too slow to do it for every pair.

   private

      function Size_Freed
        (Is_Deleted : not null access function (Item : Item_Ptr)
                                                return Boolean) return Sizes;
      --  Data that no longer exists after deleting those files

      procedure Decide_Outcomes (Match : Match_Ptr);
      --  Find out which files in the match set are to be deleted

      procedure Spare_Repositories (Matches : Match_Lists.List);
      --  Given all match sets, already decided, keep the files in repositories
      --  that wouldn't be completely deleted.

      procedure Report_Matches (Matches : Match_Lists.List);
      --  Decide, report and enqueue for deletion these match sets. All links
      --  to the same data must be in the same call.

      procedure Complete_Size (Size : Sizes);
      --  To be called once there can't be more matches of this size. Reports
      --  them, or defers it if it is too early.

      procedure Sweep_Counts_Above (Min_Size : Sizes'Base);
      --  Report and remove all Pair_Counts_By_Size entries with
      --  Key > Min_Size and count = 0, skipping the size currently being
      --  generated.

      procedure Update_Directory_Overlap (First, Second : Item_Ptr);

      procedure Report_Directory_Overlaps;

      Busy_Workers : Natural := 0;
      --  To detect termination

      Items : Item_Sets_By_Size.Set;
      Item_Counts_By_Size : Size_Counters.Map;
      --  How many items of each size. If >1, we use it for progress stats

      Pair_Counts_By_Size : Size_Counters.Map;
      --  We use this set to ascertain when matches can be reported, see below.
      --  It represents the amount of pairs to be attempted for a given size.

      Acum_Size      : Defol.Sizes := 0;
      Acum_Processed : Defol.Sizes := 0;
      Acum_Items     : Item_Sets.Set;
      --  Items already processed/hashed.
      --  These are only used for estimating progress
      Candidates_Count : Natural := 0;
      --  Possible duplicate files, for stats

      Sizes_Processed   : Natural := 0;
      Sizes_With_Pairs  : Natural := 0;
      --  These are only used for estimating progress

      Dupes               : Natural := 0;
      --  Duplicates found, just because
      Duped               : Sizes   := 0;
      --  Duplicated space, for stats (doesn't include original file)

      Files_To_Delete    : Natural := 0;
      Folders_To_Delete  : Natural := 0;
      Files_Size_To_Free : Sizes := 0; -- Excluding links to remaining data
      Doomed_Folders     : Item_Sets.Set;
      --  What is intended to be deleted

      Deletion_Errors : String_Vectors.Vector;
      Not_Deleted     : Item_Sets.Set;
      --  Errors encountered during deletion, and what they affected

      Doomed_Size         : Sizes   := 0;
      Linked_Files        : Natural := 0;
      Linked_Size         : Sizes   := 0;
      --  Data that would be freed by deleting all files that could be, and
      --  files among those that don't free anything.

      Older_Files         : Natural := 0;
      --  Files that could be deleted and are older than all copies to be kept

      Total_Files_Seen    : Natural := 0;
      --  Total number of unique paths processed

      Total_Size_Seen     : Sizes := 0;
      --  Total size of all files enumerated

      Match_Sets_Found    : Natural := 0;
      --  Number of matching sets found

      Files_Below_Min_Size : Natural := 0;
      --  Files skipped because they are below Min_Size
      Files_Above_Max_Size : Natural := 0;
      --  Files skipped because they are above Max_Size
      Symbolic_Links_Skipped : Natural := 0;
      --  Symbolic links encountered
      Special_Files_Skipped : Natural := 0;
      --  Special files encountered
      Unreadable_Files_Skipped : Natural := 0;
      --  Files that couldn't be read

      Pairs : Pair_Lists.List;
      --  Those are pairs of files of the same size to be compared

      Generated_Pairs : Natural := 0;
      --  Total pairs generated, for stats
      Processed_Pairs : Natural := 0;
      --  Pairs already evaluated for identity, for stats

      Generation_Complete      : Boolean := False;
      --  Set by Generator_Done; used in the Get barrier and Wait_For_Matching.

      Generation_In_Progress   : Boolean := False;
      Current_Generating_Size  : Sizes   := 0;
      --  Tracks the size currently being generated. Done uses this to skip
      --  reporting the current generating size (more pairs may still arrive).
      --  Done sweeps Pair_Counts_By_Size for larger (already-fully-generated)
      --  sizes that have reached zero, reporting and removing them there.

      --  The rationale here is that when Pairs is empty, we generate new pairs
      --  from the largest pending size in Sizes. Once all pairs of the same
      --  size are generated, the corresponding items are removed from Items.

      --  As matches are reported, we record them by ID.
      --  Eventually all files in the same match group will be registered. We
      --  report all matches in the same size simultaneously (as once a size is
      --  processed, there can't be more matches incoming). We know a size is
      --  safe to report once the pair count for a size reaches zero.

      Pending_Matches     : Id_Match_Maps.Map;
      --  Those are actual matching files grouped by their match set (all
      --  identical files in one set). Those are deleted after being reported
      --  to the logfile. Once a size is fully explored, pending matches are
      --  reported and purged.

      Deferred_Matches    : Match_Lists.List;
      --  Match sets to be reported when matching is complete, in this order

      Spared_Repositories : String_Vectors.Vector;
      --  Descriptions of the repositories in which something could be deleted,
      --  but won't.

      --  Report file management
      Report_File : Ada.Streams.Stream_IO.File_Type;
      File_Open   : Boolean := False;

      --  Overlapping dirs

      Overlaps : Overlap_Maps.Map;

      Dir_Overlaps_Reported : Boolean := False;

      --  Deletion queue
      Deletion_Queue : String_Lists.List;
      Deletion_Queue_Shutdown : Boolean := False;
      Deletions_Started     : Natural := 0;
      Files_Deleted_Count   : Natural := 0;
      Folders_Deleted_Count : Natural := 0;
      --  The last two are only for successful deletions, or skipped ones when
      --  not really deleting.

      Last_Progress_Size   : Sizes   := 0;
      Last_Generator_Count : Natural := 0;
      Last_Generator_Total : Natural := 0;

   end Pending_Items;

   ----------------
   -- Id_Counter --
   ----------------

   protected Id_Counter is

      procedure Next_Id (Id : out Positive);
      --  Returns the next sequential ID atomically

   private

      Current_Id : Natural := 0;

   end Id_Counter;

   -----------
   -- Items --
   -----------

   --  Registers all items found. For now it only serves to track accumulated
   --  parent sizes, which could be done in Pending_Items, but that's a
   --  refactor for another day.

   protected Items is

      procedure Add (Path : Den.Path; Item : Item_Ptr);

      function Get (Path : Den.Path) return Item_Ptr;

      function Contains (Path : Den.Path) return Boolean;

      procedure Iterate
        (Process : not null access procedure (Item : Item_Ptr));
      --  In path order, so folders always precede their contents

   private

      Map : Path_To_Item_Maps.Map;

      Folders : Id_Item_Maps.Map;
      --  To detect the ones that can be reached through several paths

   end Items;

   type Dir_Overlap is record
      Dir     : Item_Ptr;
      Overlap : Sizes := 0;
   end record;

   type Overlapping_Set is record
      --  A set of dirs that have matching contents. We need to track the size
      --  of the largest dir in it, all dirs that have some common content, and
      --  the amount of overlapping content in each dir.
      Largest_Size : Sizes := 0; -- This allows finding what's 100% overlap
   end record;

   New_Line : constant String := (if GNAT.OS_Lib.Directory_Separator = '/'
                                  then "" & ASCII.LF
                                  else "" & ASCII.CR & ASCII.LF);

   Default_Report_Name : constant String := "defol_report.txt";

   Report_File_Name : constant String :=
     (if Report_Path = "" then Default_Report_Name else Report_Path);
   --  Name of the report file generated by defol

   Report_Identity : Defol_File_Ids.Identity;
   --  Only known when there's a Report_Path. That file must be neither
   --  compared, as we are writing to it, nor removed as part of the cleanup.

   First_Root : Item_Ptr;
   --  The first root given in the command line is special, as it determines
   --  the kind of matches. This is always valid, even when only one root is
   --  being processed.

   Single_Root : Boolean := True;
   --  True when only one root is given. Initialized in main when more roots
   --  given.

   function Counter (I, N : Long_Long_Integer) return String;
   --  Format a counter string like "(123/456)"

   protected Logger is
      procedure Error (Msg : String);
      procedure Warning (Msg : String);
      procedure Info (Msg : String);
      procedure Debug (Msg : String);
      procedure Step (Pre  : String;
                      I, N : Long_Long_Integer := 0;
                      Post : String := "");
      --  Progress of the current phase, shown only in a terminal

      procedure Completed (Info : String);
      --  Say that a phase is complete, also when not in a terminal

      procedure Put_Line (Msg : String := "");
      --  Bypass logger levels and decorators; just print a line as long as
      --  log level is not error only.
   end Logger;

private

   --  Load tracking statistics, modified only by the Load_Tracker task, and
   --  only before matching is complete, so no race condition here.
   Total_CPU_Samples : Natural := 0;
   Sample_Count      : Natural := 0;

   IO_Wait_Seconds : Duration := 0.0;
   --  Total seconds waiting for reads (rough approx, avg per worker)

   procedure Add_Wait (D : Duration);
   --  Adds to IO wait taking into account number of workers

   ---------
   -- "<" --
   ---------

   function Earlier_Path (L, R : Item_Ptr) return Boolean
   is (L.Path < R.Path);

   function Should_Match_Pair (Item1, Item2 : Item_Ptr) return Boolean;
   --  True when the two items should be matched against each other.
   --  Checks root membership rules (Match_Family, Match_Outsiders,
   --  First_Root). It is presumed they already have the same Pairing_Key.

   function Pairing_Key (Item : Item_Ptr) return String;
   --  Only items with the same key can match, according to Same_Path and
   --  Namesake. Without either of those, all items have the same key.

end Defol;
