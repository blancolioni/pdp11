with Ada.Command_Line;
with Ada.Text_IO;

with Pdp11;                            use Pdp11;
with Pdp11.Addressable.Memory;
with Pdp11.Devices.Command_Line.Parse;
with Pdp11.Devices.Line_Clock;
with Pdp11.Devices.RAM;
with Pdp11.ISA;
with Pdp11.Machine;                    use Pdp11.Machine;

--  Tests of the emulator as a library: each runs a few hand-assembled
--  instructions from address 1000 (octal)

procedure Pdp11_Tests is

   use type Pdp11.ISA.Microsecond_Duration;

   type Word_Array is array (Positive range <>) of Word_16;

   Start  : constant := 8#1000#;
   A_At   : constant := 8#4000#;
   B_At   : constant := 8#4004#;
   Second : constant := 1_000_000.0;

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Name : String; Pass : Boolean);

   function New_Machine (Code : Word_Array) return Reference;
   --  A machine with 8 kB of memory, ready to run Code

   function Fault_Of
     (Code : Word_Array;
      A, B : Float_32 := 0.0)
      return Fault_Type;
   --  How Code ends, with A and B in memory

   function Branches
     (Test   : Word_Array;
      Branch : Word_16;
      A, B   : Float_32)
      return Boolean;
   --  Whether Branch is taken after Test, with all flags set before it

   procedure Test_Compare;
   procedure Test_Faults;
   procedure Test_Stack;
   procedure Test_Test;
   procedure Test_Wait;

   --------------
   -- Branches --
   --------------

   function Branches
     (Test   : Word_Array;
      Branch : Word_16;
      A, B   : Float_32)
      return Boolean
   is
      M : constant Reference :=
            New_Machine
              ([8#172437#, A_At, 8#000277#]    --  ldf @#a, ac0; scc
               & Test
               & [Branch + 1, 0, 8#005202#, 0]);  --  halt; inc r2; halt
   begin
      M.Set_Float_32 (A_At, A);
      M.Set_Float_32 (B_At, B);
      M.Set_Register (2, 0);
      M.Execute_Quantum (Second);
      return M.Get_Register (2) = 1;
   end Branches;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Pass : Boolean) is
   begin
      Checks := Checks + 1;
      if not Pass then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
      end if;
   end Check;

   --------------
   -- Fault_Of --
   --------------

   function Fault_Of
     (Code : Word_Array;
      A, B : Float_32 := 0.0)
      return Fault_Type
   is
      M : constant Reference := New_Machine (Code);
   begin
      M.Set_Float_32 (A_At, A);
      M.Set_Float_32 (B_At, B);
      M.Execute_Quantum (Second);
      return M.Fault;
   end Fault_Of;

   -----------------
   -- New_Machine --
   -----------------

   function New_Machine (Code : Word_Array) return Reference is
      M : constant Reference := new Instance;
   begin
      M.Create (Pdp11.Addressable.Memory.Create);
      M.Add_Device (Pdp11.Devices.RAM.Create (0, 8#17777#));
      for I in Code'Range loop
         M.Set_Word_16 (Start + 2 * Address_Type (I - Code'First), Code (I));
      end loop;
      M.Set_Register (6, 8#700#);
      M.Set_Register (7, Start);
      return M;
   end New_Machine;

   ------------------
   -- Test_Compare --
   ------------------

   procedure Test_Compare is
      Cmpf : constant Word_Array := [8#173437#, B_At];  --  cmpf @#b, ac0
      BEQ  : constant := 8#001400#;
      BLT  : constant := 8#002400#;
      BGT  : constant := 8#003000#;
   begin
      Check ("cmpf 1, 2: blt", Branches (Cmpf, BLT, A => 2.0, B => 1.0));
      Check ("cmpf 1, 2: bgt", not Branches (Cmpf, BGT, A => 2.0, B => 1.0));
      Check ("cmpf 1, 2: beq", not Branches (Cmpf, BEQ, A => 2.0, B => 1.0));
      Check ("cmpf 2, 1: blt", not Branches (Cmpf, BLT, A => 1.0, B => 2.0));
      Check ("cmpf 2, 1: bgt", Branches (Cmpf, BGT, A => 1.0, B => 2.0));
      Check ("cmpf 2, 2: beq", Branches (Cmpf, BEQ, A => 2.0, B => 2.0));
      Check ("cmpf 2, 2: blt", not Branches (Cmpf, BLT, A => 2.0, B => 2.0));
      Check ("cmpf of far apart numbers",
             Branches (Cmpf, BLT, A => 3.0E38, B => -3.0E38));
   end Test_Compare;

   -----------------
   -- Test_Faults --
   -----------------

   procedure Test_Faults is
      Ldf_A : constant Word_Array := [8#172437#, A_At];  --  ldf @#a, ac0
      M     : Reference;
      Used  : Pdp11.ISA.Microsecond_Duration;
   begin
      Check ("halt", Fault_Of ([0]) = Halt_Instruction);
      Check ("bus error",
             Fault_Of ([8#005737#, 8#160000#, 0]) = Bus_Error);
      Check ("illegal instruction",
             Fault_Of ([8#172407#, 0]) = Illegal_Instruction);
      Check ("divf by zero",
             Fault_Of (Ldf_A & [8#174437#, B_At, 0], A => 1.0)
             = Divide_By_Zero);
      Check ("modf by zero",
             Fault_Of (Ldf_A & [8#171437#, B_At, 0], A => 1.0)
             = Divide_By_Zero);
      Check ("normv of zero", Fault_Of ([8#000220#, 0]) = Divide_By_Zero);
      Check ("mulf overflow",
             Fault_Of (Ldf_A & [8#171037#, B_At, 0], 1.0E30, 1.0E30)
             = Arithmetic_Error);

      M := New_Machine ([0, 8#005202#, 0]);  --  halt; inc r2; halt
      M.Set_Register (2, 0);
      M.Execute_Quantum (100.0);
      Check ("message", M.Fault_Message /= "");
      M.Execute_Quantum (100.0, Used);
      Check ("a faulty machine stands still",
             Used = 0.0 and then M.Get_Register (2) = 0);
      M.Clear_Fault;
      Check ("no message", M.Fault_Message = "");
      M.Execute_Quantum (100.0);
      Check ("and goes on when told", M.Get_Register (2) = 1);

      M := New_Machine ([8#000777#]);  --  br .
      M.Execute_Quantum (1000.0, Used);
      Check ("an endless loop ends with the quantum",
             Used in 1000.0 .. 1010.0 and then M.Fault = No_Fault);
   end Test_Faults;

   ----------------
   -- Test_Stack --
   ----------------

   procedure Test_Stack is
      C_At : constant := 8#4010#;
      M    : Reference;
      X    : Float_32;
   begin
      M := New_Machine
        ([8#172437#, A_At,     --  ldf @#a, ac0
          8#174046#,           --  stf ac0, -(sp)
          8#172526#, 0]);      --  ldf (sp)+, ac1; halt
      M.Set_Float_32 (A_At, 1.5);
      M.Execute_Quantum (Second);
      Check ("push and pop a float",
             M.Get_Float_Register (1) = 1.5
             and then M.Get_Register (6) = 8#700#);
      M.Get_Float_32 (8#674#, X);
      Check ("a pushed float is like any other", X = 1.5);

      M := New_Machine ([8#174021#, 0]);  --  stf ac0, (r1)+
      M.Set_Float_Register (0, 2.5);
      M.Set_Register (1, A_At);
      M.Execute_Quantum (Second);
      M.Get_Float_32 (A_At, X);
      Check ("stf ac0, (r1)+", X = 2.5 and then M.Get_Register (1) = B_At);

      M := New_Machine ([8#170741#, 0]);  --  negf -(r1)
      M.Set_Float_32 (A_At, 1.5);
      M.Set_Register (1, B_At);
      M.Execute_Quantum (Second);
      M.Get_Float_32 (A_At, X);
      Check ("negf -(r1)", X = -1.5 and then M.Get_Register (1) = A_At);

      M := New_Machine ([8#170721#, 0]);  --  negf (r1)+
      M.Set_Float_32 (A_At, 1.5);
      M.Set_Register (1, A_At);
      M.Execute_Quantum (Second);
      M.Get_Float_32 (A_At, X);
      Check ("negf (r1)+", X = -1.5 and then M.Get_Register (1) = B_At);

      M := New_Machine
        ([8#007037#, A_At,     --  ldv v0, @#a
          8#007446#,           --  stv v0, -(sp)
          8#007126#,           --  ldv v1, (sp)+
          8#007537#, 8#5000#,  --  stv v1, @#5000
          0]);
      M.Set_Float_32 (A_At, 1.0);
      M.Set_Float_32 (B_At, 2.0);
      M.Set_Float_32 (C_At, 3.0);
      M.Execute_Quantum (Second);
      M.Get_Float_32 (8#5000#, X);
      Check ("push and pop a vector: x", X = 1.0);
      M.Get_Float_32 (8#5010#, X);
      Check ("push and pop a vector: z",
             X = 3.0 and then M.Get_Register (6) = 8#700#);
   end Test_Stack;

   ---------------
   -- Test_Test --
   ---------------

   procedure Test_Test is
      Tstf : constant Word_Array := [8#170537#, B_At];  --  tstf @#b
      BEQ  : constant := 8#001400#;
      BLT  : constant := 8#002400#;
      BGT  : constant := 8#003000#;
      M    : Reference;
   begin
      Check ("tstf -1", Branches (Tstf, BLT, A => 0.0, B => -1.0));
      Check ("tstf 0", Branches (Tstf, BEQ, A => 1.0, B => 0.0));
      Check ("tstf 1", Branches (Tstf, BGT, A => 0.0, B => 1.0));
      Check ("tstf ac0", Branches ([8#170500#], BLT, A => -1.0, B => 0.0));

      M := New_Machine ([8#170521#, 0]);  --  tstf (r1)+
      M.Set_Register (1, A_At);
      M.Execute_Quantum (Second);
      Check ("tstf (r1)+", M.Get_Register (1) = B_At);
   end Test_Test;

   ---------------
   -- Test_Wait --
   ---------------

   procedure Test_Wait is
      Code : constant Word_Array :=
               [8#106427#, 0,                      --  mtps #0
                8#012737#, 8#100#, 8#177546#,      --  mov #100, @#lks
                1, 8#005202#, 0];                  --  wait; inc r2; halt
      M    : Reference := New_Machine ([1, 0]);
      Used : Pdp11.ISA.Microsecond_Duration;
   begin
      M.Execute_Quantum (1000.0, Used);
      Check ("wait ends with the quantum",
             Used in 1000.0 .. 1005.0 and then M.Fault = No_Fault);
      M.Execute_Quantum (1000.0, Used);
      Check ("and goes on in the next",
             Used in 1000.0 .. 1005.0 and then M.Fault = No_Fault);

      M := New_Machine (Code);
      M.Add_Device
        (Pdp11.Devices.Line_Clock.Load
           (Pdp11.Devices.Command_Line.Parse ("line-clock"), M));
      M.Set_Word_16 (8#100#, 8#2000#);
      M.Set_Word_16 (8#102#, 8#340#);
      M.Set_Word_16 (8#2000#, 2);              --  rti
      M.Set_Register (2, 0);
      M.Execute_Quantum (10_000.0);
      Check ("waiting for the clock",
             M.Fault = No_Fault and then M.Get_Register (2) = 0);
      M.Execute_Quantum (15_000.0);
      Check ("the clock ends a wait",
             M.Fault = Halt_Instruction and then M.Get_Register (2) = 1);
   end Test_Wait;

begin
   Test_Compare;
   Test_Test;
   Test_Stack;
   Test_Wait;
   Test_Faults;
   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Pdp11_Tests;
