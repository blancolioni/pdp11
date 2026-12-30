# pdp11
 Pdp11 emulator

## Goals
- Accurate timing
- Peripherals: line clock, rf11, tty
- FP-11
- Easy embedding
- VIC-II device
- Runs Unix

## Projects

- `pdp11.gpr` is the emulator as a library.
- `pdp11_driver.gpr` is the `pdp11-driver` program. `alr build` builds both.
- `tests` is a crate of its own: `cd tests && alr build && ./bin/pdp11_tests`

## Embedding

```ada
M : Pdp11.Machine.Instance;
...
M.Create (Pdp11.Addressable.Memory.Create);
M.Add_Device (Pdp11.Devices.RAM.Create (0, 8#17777#));
--  put a program at 1000 with M.Set_Word_16
M.Set_Register (6, 8#1000#);
M.Set_Register (7, 8#1000#);

M.Execute_Quantum (2_000.0);   --  2 ms of the machine's own time
if M.Fault /= Pdp11.Machine.No_Fault then
   Put_Line (M.Fault_Message);
end if;
```

- A program that fails or halts does not raise anything out of
  `Execute_Quantum`. It leaves a `Fault`, and the machine stands still until
  `Clear_Fault`.
- `WAIT` uses up the rest of the quantum, unless a device interrupts.
- A host maps its own data into memory with a device: extend
  `Pdp11.Devices.Instance`.

## Floating point

Unlike a real FP-11:

- Numbers are IEEE singles, with the low word first.
- Instructions set the processor's condition codes directly, so there is no
  `CFCC`.
- Dividing by zero, overflow and operands that are not numbers are faults.
- There are vector instructions, such as `LDV`, `SUBV` and `NORMV`.
