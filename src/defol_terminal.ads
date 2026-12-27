package Defol_Terminal is

   function Is_TTY return Boolean;
   --  Says if stdout is a terminal

   function Columns return Positive;
   --  From the COLUMNS environment variable, or else the actual terminal
   --  width, or else 80.

   function Rows return Natural;
   --  Zero if unknown

end Defol_Terminal;
