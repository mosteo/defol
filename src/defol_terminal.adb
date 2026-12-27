with Ada.Environment_Variables;

with Interfaces.C;
with Interfaces.C_Streams;

package body Defol_Terminal is

   use Interfaces.C;

   Default_Columns : constant := 80;

   procedure Terminal_Size (Columns, Rows : out int)
     with Import, Convention => C, External_Name => "defol_terminal_size";

   ------------
   -- Is_TTY --
   ------------

   function Is_TTY return Boolean is
      use Interfaces.C_Streams;
   begin
      return isatty (fileno (stdout)) /= 0;
   end Is_TTY;

   -------------
   -- Columns --
   -------------

   function Columns return Positive is

      -----------------
      -- Environment --
      -----------------

      function Environment return Natural is
      begin
         return Natural'Value
           (Ada.Environment_Variables.Value ("COLUMNS", "0"));
      exception
         when Constraint_Error =>
            return 0;
      end Environment;

      From_Env : constant Natural := Environment;
      Width    : int;
      Unused   : int;
   begin
      if From_Env > 0 then
         return From_Env;
      end if;

      Terminal_Size (Width, Unused);
      return (if Width > 0 then Positive (Width) else Default_Columns);
   end Columns;

   ----------
   -- Rows --
   ----------

   function Rows return Natural is
      Unused : int;
      Height : int;
   begin
      Terminal_Size (Unused, Height);
      return Natural (int'Max (0, Height));
   end Rows;

end Defol_Terminal;
