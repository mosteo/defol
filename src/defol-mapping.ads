generic
package Defol.Mapping is

   --  Visual view of the duplicated data

   subtype Widths is Positive range 24 .. 400;
   --  Of the whole map

   procedure Print_Map (Mode  : Defol_Treemap.Modes;
                        Width : Natural := 0)
     with Pre => Width in 0 | Widths;
   --  Print to stdout the map of the only root, or of the first two roots
   --  side by side. To be used once matching is complete. When Width is zero,
   --  use the one of the terminal, within limits.

end Defol.Mapping;
