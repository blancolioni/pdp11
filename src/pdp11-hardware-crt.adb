package body Pdp11.Hardware.CRT is

   type Across_Pixel_Range is range 0 .. 402;
   type Down_Pixel_Range is range 0 .. 311;

   type Screen_Pixels is
     array (Down_Pixel_Range, Across_Pixel_Range) of Word_32;

   type Instance is new Hardware_Interface with
      record
         Raster  : Raster_Signal;
         RGB     : RGB_Signal;
         X       : Across_Pixel_Range := 0;
         Y       : Down_Pixel_Range := 0;
         Elapsed : ISA.Microsecond_Duration := 0.0;
         Pixels  : Screen_Pixels := [others => [others => 0]];
      end record;

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration);

   ------------
   -- Create --
   ------------

   function Create
     (Raster : Raster_Signal;
      RGB    : RGB_Signal)
      return Reference
   is
   begin
      return new Instance'
        (Raster => Raster,
         RGB    => RGB,
         others => <>);
   end Create;

   ----------
   -- Tick --
   ----------

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration)
   is
      use type ISA.Microsecond_Duration;
   begin
      This.Elapsed := This.Elapsed + Elapsed;
      while This.Elapsed >= 1.0 loop
         This.Pixels (This.Y, This.X) := This.RGB.all;
         if This.X < Across_Pixel_Range'Last then
            This.X := This.X + 1;
         else
            This.X := 0;
            if This.Y < Down_Pixel_Range'Last then
               This.Y := This.Y + 1;
            else
               This.Y := 0;
            end if;
            This.Raster.all := Word_8 (This.Y mod 256);
         end if;
         This.Elapsed := This.Elapsed - 1.0;
      end loop;
   end Tick;

end Pdp11.Hardware.CRT;
