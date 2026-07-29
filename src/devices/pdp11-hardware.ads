with Pdp11.ISA;

package Pdp11.Hardware is

   type Hardware_Interface is interface;
   type Reference is access all Hardware_Interface'Class;

   procedure Tick
     (This    : in out Hardware_Interface;
      Elapsed : ISA.Microsecond_Duration)
   is abstract;

end Pdp11.Hardware;
