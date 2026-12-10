------------------------------------------------------------------------------
--                             G N A T - L L V M                            --
--                                                                          --
--                     Copyright (C) 2013-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

with System;
with LLVM.Debug_Info; use LLVM.Debug_Info;

package GNATLLVM.Wrapper is

   function Get_Latest_Instruction (Bld : Builder_T) return Value_T
     with Import, Convention => C, External_Name => "Get_Latest_Instruction";

   function Create_MDBuilder_In_Context (Ctx : Context_T) return MD_Builder_T
     with Import, Convention => C,
          External_Name => "Create_MDBuilder_In_Context";

   function Create_TBAA_Root (MDBld : MD_Builder_T) return Metadata_T
     with Import, Convention => C, External_Name => "Create_TBAA_Root";
   --  Create the root of the TBAA metadata tree

   function Create_TBAA_Scalar_Type_Node
     (Ctx    : Context_T;
      MDBld  : MD_Builder_T;
      Name   : String;
      Size   : ULL;
      Parent : Metadata_T) return Metadata_T
     with Inline;
   --  Create a TBAA metadata node for a scalar type

   function Create_TBAA_Struct_Type_Node
     (Ctx        : Context_T;
      MDBld      : MD_Builder_T;
      Name       : String;
      Size       : ULL;
      Num_Fields : Nat;
      Parent     : Metadata_T;
      Fields     : System.Address;
      Offsets    : System.Address;
      Sizes      : System.Address) return Metadata_T
     with Inline;
   --  Create a TBAA metadata node for an aggregate type

   function Create_TBAA_Struct_Node
     (Ctx        : Context_T;
      MDBld      : MD_Builder_T;
      Num_Fields : Nat;
      TBAAs      : System.Address;
      Offsets    : System.Address;
      Sizes      : System.Address) return Metadata_T
     with Import, Convention => C, External_Name => "Create_TBAA_Struct_Node";

   function Create_TBAA_Access_Tag
     (MDBld                  : MD_Builder_T;
      Base_Type, Access_Type : Metadata_T;
      Offset, Size           : ULL) return Metadata_T
     with Import, Convention => C, External_Name => "Create_TBAA_Access_Tag";

   procedure Add_TBAA_Access (Value : Value_T; TBAA : Metadata_T)
     with Import, Convention => C, External_Name => "Add_TBAA_Access";

   procedure Add_Cold_Attribute (Func : Value_T)
     with Import, Convention => C, External_Name => "Add_Cold_Attribute";

   procedure Add_Asm_Element_Type
     (Call : Value_T; Index : unsigned; Element_Type : Type_T)
     with Import, Convention => C, External_Name => "Add_Asm_Element_Type";
   --  Set the elementtype attribute on an indirect asm argument

   procedure Set_Asm_Location (Call : Value_T; Location : ULL)
     with Import, Convention => C, External_Name => "Set_Asm_Location";
   --  Attach a GNAT source location as an inline asm diagnostic cookie

   procedure Install_Asm_Diagnostic_Handler
     (Ctx : Context_T; Callback : System.Address)
     with Import, Convention => C,
          External_Name => "Install_Asm_Diagnostic_Handler";

   type Asm_Constraint_Kind is
     (Invalid_Constraint, Value_Constraint, Memory_Constraint,
      Read_Write_Constraint)
     with Convention => C;
   for Asm_Constraint_Kind use
     (Invalid_Constraint => -1, Value_Constraint => 0,
      Memory_Constraint => 1, Read_Write_Constraint => 2);
   --  The kinds of asm constraints that we're interested in. Note the matching
   --  C++ definition in llvm_wrapper.cc.

   function Classify_Asm_Constraint
     (Target_Info       : Target_Info_T;
      Constraint        : String;
      Output_Constraint : String;
      Is_Output         : Boolean) return Asm_Constraint_Kind
     with Inline;
   --  Classify an operand constraint. Memory constraints allow only memory;
   --  read/write outputs are unsupported.

   procedure Add_Dereferenceable_Attribute
     (Func : Value_T; Idx : unsigned; Bytes : ULL)
     with Import, Convention => C,
          External_Name => "Add_Dereferenceable_Attribute";

   procedure Add_Dereferenceable_Attribute (Func : Value_T; Bytes : ULL)
     with Import, Convention => C,
          External_Name => "Add_Ret_Dereferenceable_Attribute";

   procedure Add_Dereferenceable_Or_Null_Attribute
     (Func : Value_T; Idx : unsigned; Bytes : ULL)
     with Import, Convention => C,
          External_Name => "Add_Dereferenceable_Or_Null_Attribute";

   procedure Add_Dereferenceable_Or_Null_Attribute
     (Func : Value_T; Bytes : ULL)
     with Import, Convention => C,
          External_Name => "Add_Ret_Dereferenceable_Or_Null_Attribute";

   procedure Add_Inline_Always_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Inline_Always_Attribute";

   procedure Add_Inline_Hint_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Inline_Hint_Attribute";

   procedure Add_Inline_No_Attribute (Func : Value_T)
     with Import, Convention => C, External_Name => "Add_Inline_No_Attribute";

   procedure Add_Named_Attribute
     (Func : Value_T; Name, Value : String; Ctx : Context_T)
     with Pre => Present (Is_A_Function (Func)), Inline;

   procedure Add_Nest_Attribute (Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name =>  "Add_Nest_Attribute";

   procedure Add_Noalias_Attribute (Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name => "Add_Noalias_Attribute";

   procedure Add_Noalias_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Ret_Noalias_Attribute";

   procedure Add_Nocapture_Attribute
     (Context : Context_T; Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name => "Add_Nocapture_Attribute";

   procedure Add_Non_Null_Attribute (Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name => "Add_Non_Null_Attribute";

   procedure Add_Non_Null_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Ret_Non_Null_Attribute";

   procedure Add_Readonly_Attribute (Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name => "Add_Readonly_Attribute";

   procedure Add_Readonly_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Fn_Readonly_Attribute";

   procedure Add_Writeonly_Attribute (Func : Value_T; Idx : unsigned)
     with Import, Convention => C, External_Name => "Add_Writeonly_Attribute";

   procedure Add_Optimize_For_Size_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Optimize_For_Size_Attribute";

   procedure Add_Opt_For_Fuzzing_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Opt_For_Fuzzing_Attribute";

   procedure Add_Sanitize_Address_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Sanitize_Address_Attribute";

   procedure Add_Sanitize_HW_Address_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Sanitize_HW_Address_Attribute";

   procedure Add_No_Implicit_Float_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_No_Implicit_Float_Attribute";

   procedure Add_No_Red_Zone_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_No_Red_Zone_Attribute";

   procedure Add_Uwtable_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Uwtable_Attribute";

   procedure Add_Hardware_Shadow_Stack_Attribute (Func : Value_T)
     with Import, Convention => C,
          External_Name => "Add_Hardware_Shadow_Stack_Attribute";

   function Has_Inline_Attribute (Func : Value_T) return Boolean
     with Pre => Present (Is_A_Function (Func));

   function Has_Inline_Always_Attribute (Func : Value_T) return Boolean
     with Pre => Present (Is_A_Function (Func));

   function Has_Nest_Attribute (Func : Value_T; Idx : unsigned) return Boolean
     with Pre => Present (Is_A_Function (Func));

   function Call_Param_Has_Nest (V : Value_T; Idx : unsigned) return Boolean
     with Pre => Present (Is_A_Call_Inst (V));

   procedure Set_DSO_Local (V : Value_T)
     with Import, Convention => C, External_Name => "Set_DSO_Local";

   function Is_Constant_Data (V : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Is_Constant_Data";

   function Build_Extract_Value
     (Bld      : Builder_T;
      Aggr     : Value_T;
      Idx_List : System.Address;
      Num_Idx  : unsigned;
      Name     : String) return Value_T
     with Inline;

   function Build_Insert_Value
     (Bld      : Builder_T;
      Aggr     : Value_T;
      Elt      : Value_T;
      Idx_List : System.Address;
      Num_Idx  : unsigned;
      Name     : String) return Value_T
     with Inline;

   function Build_MemCpy
     (Bld         : Builder_T;
      Dst         : Value_T;
      Dst_Align   : unsigned;
      Src         : Value_T;
      Src_Align   : unsigned;
      Size        : Value_T;
      Is_Volatile : Boolean;
      TBAA        : Metadata_T;
      TBAA_Struct : Metadata_T;
      Scope       : Metadata_T;
      NoAlias     : Metadata_T) return Value_T
     with Inline;

   function Build_MemMove
     (Bld         : Builder_T;
      Dst         : Value_T;
      Dst_Align   : unsigned;
      Src         : Value_T;
      Src_Align   : unsigned;
      Size        : Value_T;
      Is_Volatile : Boolean;
      TBAA        : Metadata_T;
      Scope       : Metadata_T;
      NoAlias     : Metadata_T) return Value_T
     with Inline;

   function Build_MemSet
     (Bld         : Builder_T;
      Ptr         : Value_T;
      Val         : Value_T;
      Size        : Value_T;
      Align       : unsigned;
      Is_Volatile : Boolean;
      TBAA        : Metadata_T;
      Scope       : Metadata_T;
      NoAlias     : Metadata_T) return Value_T
     with Inline;

   function Create_Lifetime_Start
     (Bld  : Builder_T;
      Ptr  : Value_T;
      Size : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Lifetime_Start";

   function Create_Lifetime_End
     (Bld  : Builder_T;
      Ptr  : Value_T;
      Size : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Lifetime_End";

   function Create_Invariant_Start
     (Bld  : Builder_T;
      Ptr  : Value_T;
      Size : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Invariant_Start";

   procedure Create_Fake_Use
     (Bld : Builder_T; Module : Module_T; Var : Value_T)
     with Import, Convention => C, External_Name => "Create_Fake_Use";
   --  Create an llvm.fake.use, if possible.

   function Does_Not_Throw (Fn : Value_T) return Boolean
     with Pre => Present (Is_A_Function (Fn)), Inline;

   function Does_Not_Return (Fn : Value_T) return Boolean
     with Pre => Present (Is_A_Function (Fn)), Inline;

   procedure Set_Does_Not_Throw (Fn : Value_T)
     with Import, Convention => C, External_Name => "Set_Does_Not_Throw";

   procedure Set_Does_Not_Return (Fn : Value_T)
     with Import, Convention => C, External_Name => "Set_Does_Not_Return";

   procedure Initialize_LLVM
     with Import, Convention => C, External_Name => "Initialize_LLVM";
   --  Initializes various parts of the LLVM infrastructure.

   function Get_Target_Info
     (Triple : String; CPU : String; ABI : String; Features : String)
      return Target_Info_T;
   --  Retrieve Clang's target information for use in other subprograms.

   procedure Get_Target_C_Types
     (Target_Info : Target_Info_T;
      Info        : out Target_C_Type_Info;
      Emit_C      : Boolean;
      Success     : out Boolean);
   --  Retrieve information about the C types for the target.

   procedure Set_NUW (V : Value_T)
     with Import, Convention => C, External_Name => "Set_NUW";

   procedure Set_NSW (V : Value_T)
     with Import, Convention => C, External_Name => "Set_NSW";

   function Has_NSW (V : Value_T) return Boolean
     with Pre => Present (Is_A_Instruction (V));

   procedure Set_Volatile_For_Atomic (V : Value_T)
     with Import, Convention => C, External_Name => "Set_Volatile_For_Atomic";

   procedure Set_Weak_For_Atomic_Xchg (V : Value_T)
     with Import, Convention => C, External_Name => "Set_Weak_For_Atomic_Xchg";

   procedure Add_Function_To_Module
     (Fn : Value_T; Module : Module_T; Allow_Deduplication : Boolean);

   procedure Dump_Metadata (MD : Metadata_T)
     with Import, Convention => C, External_Name => "Dump_Metadata";

   function Get_Metadata_Num_Operands (MD : Metadata_T) return Nat
     with Import, Convention => C,
          External_Name => "Get_Metadata_Num_Operands";

   function Get_Metadata_Operand (MD : Metadata_T; Idx : Nat) return Metadata_T
     with Import, Convention => C, External_Name => "Get_Metadata_Operand";

   function Get_Metadata_Operand_Constant_Value
     (MD : Metadata_T; Idx : Nat) return ULL
     with Pre => Present (MD), Inline;

   function LLVM_Optimize_Module
     (Module                      : Module_T;
      Target_Machine              : Target_Machine_T;
      Code_Opt_Level              : Nat;
      Size_Opt_Level              : Nat;
      Need_Loop_Info              : Boolean;
      Unroll_Loops                : Boolean;
      Loop_Vectorization          : Boolean;
      SLP_Vectorization           : Boolean;
      Merge_Functions             : Boolean;
      Prepare_For_Thin_LTO        : Boolean;
      Prepare_For_LTO             : Boolean;
      Reroll_Loops                : Boolean;
      Enable_Fuzzer               : Boolean;
      Enable_Address_Sanitizer    : Boolean;
      Enable_HW_Address_Sanitizer : Boolean;
      San_Cov_Allow_List          : String_Access;
      San_Cov_Ignore_List         : String_Access;
      Pass_Plugin_Names           : System.Address;
      Error_Message               : System.Address) return Boolean;
   --  Perform optimizations on the module. The function's interface mimics our
   --  LLVM bindings (e.g., LLVM.Core) by taking the address of a value of type
   --  Ptr_Err_Msg_Type for the optionally returned error message, and
   --  returning a Boolean which is true if an error occurred.

   procedure Add_Debug_Flags (Module  : Module_T;
                              Version : uint32_t)
     with Import, Convention => C, External_Name => "Add_Debug_Flags";

   function Get_Float_From_Words_And_Exp
     (Context   : Context_T;
      Typ       : Type_T;
      Exp       : Int;
      Num_Words : unsigned;
      Words     : access uint64_t) return Value_T
     with Import, Convention => C,
          External_Name => "Get_Float_From_Words_And_Exp";

   function Const_Int_Fits_In_LLI (V : Value_T) return Boolean
     with Pre => Present (Is_A_Constant_Int (V));
   --  Return True iff the value of the constant integer V is representable
   --  in a 64-bit signed integer, i.e. iff Const_Int_Get_S_Ext_Value would
   --  return its exact value.

   function Const_Int_Fits_In_ULL (V : Value_T) return Boolean
     with Pre => Present (Is_A_Constant_Int (V));
   --  Likewise for a 64-bit unsigned integer and Const_Int_Get_Z_Ext_Value

   procedure Get_Const_Int_Words (V : Value_T; Words : access uint64_t)
     with Import, Convention => C, External_Name => "Get_Const_Int_Words";
   --  Store the value of the constant integer V into the array of 64-bit
   --  words pointed to by Words, low-order word first. The array must be
   --  large enough for the width of V's type, i.e. contain one word per
   --  (started) 64 bits of that width.

   function Pred_FP
     (Context : Context_T; T : Type_T; V : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Pred_FP";

   function Get_Infinity (T : Type_T) return Value_T
     with Import, Convention => C, External_Name => "Get_Infinity";

   function Get_GEP_Constant_Offset
     (GEP : Value_T; Layout : Target_Data_T; Offset : out ULL) return Boolean
     with Inline;

   function Get_Load_Store_Type (V : Value_T) return Type_T
     with Import, Convention => C, External_Name => "Get_Load_Store_Type";

   function Get_Function_Type (V : Value_T) return Type_T
     with Import, Convention => C, External_Name => "Get_Function_Type";

   function Get_Source_Element_Type (V : Value_T) return Type_T
     with Import, Convention => C, External_Name => "Get_Source_Element_Type";

   function Is_C_String (V : Value_T) return Boolean with Inline;

   function Get_Element_Offset (T : Type_T; Idx : Int) return ULL
     with Inline;

   function Equals_Int (V : Value_T; Val : ULL) return Boolean
     with Inline;

   function Equal_Constants (V1, V2 : Value_T) return Boolean
     with Inline;

   function Struct_Has_Name (T : Type_T) return Boolean
     with Pre => Get_Type_Kind (T) = Struct_Type_Kind;

   function Value_Has_Name (V : Value_T) return Boolean
     with Pre => Present (V);

   function Is_Lifetime_Intrinsic (V : Value_T) return Boolean
     with Pre => Present (V);

   procedure Delete_Trailing_Dbg_Records (B : Basic_Block_T)
     with Import, Convention => C,
          External_Name => "Delete_Trailing_Dbg_Records";

   function Get_Unique_Predecessor (BB : Basic_Block_T) return Basic_Block_T
     with Import, Convention => C, External_Name => "Get_Unique_Predecessor";

   procedure Invert_Predicate (V : Value_T)
     with Import, Convention => C, External_Name => "Invert_Predicate";

   procedure Swap_Successors (V : Value_T)
     with Import, Convention => C, External_Name => "Swap_Successors";

   procedure Replace_Inst_With_Inst (From, To : Value_T)
     with Import, Convention => C, External_Name => "Replace_Inst_With_Inst";

   function Create_And (Op1, Op2 : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_And";

   function Create_Or  (Op1, Op2 : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Or";

   function Create_Call_2 (Fn, Op1, Op2 : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Call_2";

   function Create_Return
     (Context : Context_T; Retval : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Return";

   function Create_Br (Dest : Basic_Block_T) return Value_T
     with Import, Convention => C, External_Name => "Create_Br";

   procedure Insert_At_Block_End
     (V : Value_T; BB : Basic_Block_T; From : Value_T)
     with Import, Convention => C, External_Name => "Insert_At_Block_End";

   function Insert_Alloca_Before (Ty : Type_T; Before : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Insert_Alloca_Before";

   function Insert_Load_Before
     (Ty : Type_T; Ptr, Before : Value_T) return Value_T
     with Import, Convention => C, External_Name => "Insert_Load_Before";

   procedure Insert_Store_Before (Val, Ptr : Value_T; Before : Value_T)
     with Import, Convention => C, External_Name => "Insert_Store_Before";

   function All_Preds_Are_Unc_Branches (BB : Basic_Block_T) return Boolean
     with Pre => Present (BB), Inline;

   function Is_Dead_Basic_Block (BB : Basic_Block_T) return Boolean
     with Pre => Present (BB), Inline;

   function Get_First_Non_Phi_Or_Dbg (BB : Basic_Block_T) return Value_T
     with Import, Convention => C, External_Name => "Get_First_Non_Phi_Or_Dbg";

   function Get_Num_CDA_Elements (V : Value_T) return unsigned
     with Import, Convention => C, External_Name => "Get_Num_CDA_Elements";

   function Convert_FP_To_String
     (V : Value_T; Buffer : out String) return Integer
     with Import, Convention => C, External_Name => "Convert_FP_To_String";

   type N_O_D_Fn is access procedure (V : Value_T) with Convention => C;
   procedure Notify_On_Value_Delete (V : Value_T; Fn : N_O_D_Fn)
     with Import, Convention => C, External_Name => "Notify_On_Value_Delete";

   procedure Set_Module_PIC_PIE
     (Module : Module_T; PIC : PIC_PIE_Level; PIE : PIC_PIE_Level)
     with Import, Convention => C, External_Name => "Set_Module_PIC_PIE";

   procedure Set_Unwind_Tables
     (Module : Module_T)
     with Import, Convention => C, External_Name => "Set_Unwind_Tables";

   procedure Enable_Frame_Pointers (Module : Module_T)
     with Import, Convention => C, External_Name => "Enable_Frame_Pointers";

   function Enable_Branch_Protection
     (Module : Module_T; Target_Info : Target_Info_T) return Boolean;

   function Enable_Return_Protection
     (Module : Module_T; Target_Info : Target_Info_T) return Boolean;

   function Has_Default_PIE (Triple : String) return Boolean;

   function Has_SEH (Triple : String) return Boolean;

   function Has_Call_Graph_Section (Triple : String) return Boolean;
   --  True when the target's object format is ELF, the only one LLVM can emit
   --  a .llvm.callgraph section into

   function Has_HW_Address_Sanitizer (Triple : String) return Boolean;

   function Needs_Frame_Pointers (Triple : String) return Boolean;

   function Is_x86 (Triple : String) return Boolean;

   function Is_x86_Family (Triple : String) return Boolean;

   function Is_Windows (Triple : String) return Boolean;
   --  True if the target is a Windows (PE/COFF) target

   function Get_Personality_Function_Name (Triple : String) return String;

   function Get_Features
     (Triple, Arch, CPU, ABI  : String;
      Experimental_Extensions : Boolean) return String;

   function Get_Target_Default_CPU (Triple : String) return String;

   function Get_Normalized_CPU_Name
     (Triple, CPU : String) return String_Access;

   function Get_Target_Default_ABI (Triple, Arch, CPU : String) return String;

   function Get_Default_Address_Space
     (Layout : Target_Data_T) return unsigned
     with Import, Convention => C,
          External_Name => "Get_Default_Address_Space";

   function Need_Enable_Execute_Stack (Triple : String) return Boolean;

   procedure Print_Targets
     with Import, Convention => C, External_Name => "Print_Targets";

   function Const_String_From_Access
     (Str                 : access constant Character;
      Length              : unsigned;
      Dont_Null_Terminate : LLVM_Bool)
      return Value_T
   with Import => True,
      Convention => C,
      External_Name => "LLVMConstString";

   procedure Enable_Init_Array (Target_Machine : Target_Machine_T)
      with Import, Convention => C, External_Name => "Enable_Init_Array";
   --  Configure the target machine to put global constructors (like
   --  stand-alone library initializers) into .init_array instead of the
   --  default .ctors.

   procedure Enable_Call_Graph_Section (Target_Machine : Target_Machine_T)
      with Import, Convention => C,
           External_Name => "Enable_Call_Graph_Section";
   --  Configure the target machine to emit call-graph information into an
   --  ELF section.

   procedure Enable_Stack_Size_Section (Target_Machine : Target_Machine_T)
      with Import, Convention => C,
           External_Name => "Enable_Stack_Size_Section";
   --  Configure the target machine to emit stack-size information into an
   --  ELF section.

   procedure Enable_Function_Sections (Target_Machine : Target_Machine_T)
      with Import, Convention => C,
           External_Name => "Enable_Function_Sections";
   --  Configure the target machine to emit each function into a separate
   --  section.

   procedure Enable_Data_Sections (Target_Machine : Target_Machine_T)
      with Import, Convention => C,
           External_Name => "Enable_Data_Sections";
   --  Configure the target machine to emit each data object into a separate
   --  section.

   function Open_Callgraph_Info_File return Boolean;
   --  Open a temporary stream as the front-end call-graph info file consumed
   --  by Exp_CG.Generate_CG_Output, which emits the dispatching-call edges
   --  and the tagged-type "class{}" declarations GNATstack needs. GCC's
   --  toplev opens this file before invoking gnat1, and gnat-llvm opens it
   --  here and reads it back with Take_Callgraph_Info_Text. False if it
   --  cannot be created or is already open.

   function Take_Callgraph_Info_Text (Success : out Boolean) return String;
   --  Return everything Exp_CG.Generate_CG_Output has written to the
   --  call-graph info file, and close it. The file goes back to being
   --  unopened, so the later call of Generate_CG_Output from gnat1drv does
   --  nothing. Success is False if there is no file open, or if the text
   --  could not be read, and then the result is the empty string. An empty
   --  result with Success True means that the unit has no descriptors,
   --  which is the common case: most units declare no tagged type and
   --  contain no dispatching call.

   procedure Set_Indirect_Call_Location
     (Call : Value_T;
      File : String;
      Line : Logical_Line_Number;
      Col  : Column_Number);
   --  Tag the indirect call instruction Call with its source location as
   --  metadata. The tag survives inlining, so a post-optimization walk
   --  (Get_Indirect_Call_Edges) can emit a "__indirect_call" edge attributed
   --  to the function that actually ends up containing the call. A no-op on
   --  anything that is not an indirect call.

   function Get_Indirect_Call_Edges (Module : Module_T) return String;
   --  Walk the (optimized) Module and return a "__indirect_call" edge for
   --  every call that is still indirect there. An edge carries the tagged
   --  location as its label when the tag survived optimization and no label at
   --  all when it did not.
   --  GNATstack correlates a labelled edge with the front-end dispatching
   --  descriptor of the same location, resolving dispatch even when the
   --  source-level caller was inlined and reports an unlabelled one as
   --  an unresolved indirect call.

   procedure Append_Section_Data
     (Module : Module_T; Section : String; Text : String);
   --  Append Text to Module as the content of the named object section, as
   --  module-level inline assembly.  The linker concatenates the sections of
   --  all the objects it links, so a linked binary carries the blocks of
   --  exactly the units it contains.

   procedure Create_And_Insert_Label
     (Builder         : DI_Builder_T;
      Scope           : Metadata_T;
      Name            : String;
      File            : Metadata_T;
      Line_No         : Physical_Line_Number;
      Column_No       : Column_Number;
      Debug_Loc       : Metadata_T;
      Block           : Basic_Block_T);

   function Create_Subrange_Type
     (Builder        : DI_Builder_T;
      Scope          : Metadata_T;
      Name           : String;
      File           : Metadata_T;
      Line_Number    : Logical_Line_Number;
      Size           : ULL;
      Align_In_Bits  : Nat;
      Flags          : DI_Flags_T;
      IsUnsigned     : Boolean;
      BaseType       : Metadata_T;
      Lower_Bound    : Metadata_T;
      Upper_Bound    : Metadata_T;
      Stride         : Metadata_T;
      Bias           : Metadata_T) return Metadata_T;

   function Create_Array_Type_With_Name
     (Builder        : DI_Builder_T;
      Scope          : Metadata_T;
      Name           : String;
      File           : Metadata_T;
      Line_Number    : Logical_Line_Number;
      Size           : ULL;
      Align_In_Bits  : Nat;
      Ty             : Metadata_T;
      Stride         : Metadata_T;
      Subscripts     : Metadata_Array) return Metadata_T
     with Pre  => Present (Ty),
          Post => Present (Create_Array_Type_With_Name'Result);

   function Create_Binary_Fixed_Point_Type
     (Builder        : DI_Builder_T;
      Name           : String;
      Full_Name      : String;
      File           : Metadata_T;
      Line_Number    : Physical_Line_Number;
      Scope          : Metadata_T;
      Size           : ULL;
      Align_In_Bits  : Nat;
      Is_Unsigned    : Boolean;
      Factor         : Int) return Metadata_T;

   function Create_Decimal_Fixed_Point_Type
     (Builder        : DI_Builder_T;
      Name           : String;
      Full_Name      : String;
      File           : Metadata_T;
      Line_Number    : Physical_Line_Number;
      Scope          : Metadata_T;
      Size           : ULL;
      Align_In_Bits  : Nat;
      Is_Unsigned    : Boolean;
      Factor         : Int) return Metadata_T;

   function Create_Rational_Fixed_Point_Type
     (Builder        : DI_Builder_T;
      Name           : String;
      Full_Name      : String;
      File           : Metadata_T;
      Line_Number    : Physical_Line_Number;
      Scope          : Metadata_T;
      Size           : ULL;
      Align_In_Bits  : Nat;
      Is_Unsigned    : Boolean;
      Numerator      : Metadata_T;
      Denominator    : Metadata_T) return Metadata_T;

   function Create_Basic_Type
     (Builder      : DI_Builder_T;
      Name         : String;
      Full_Name    : String;
      File         : Metadata_T;
      Line_Number  : Physical_Line_Number;
      Scope        : Metadata_T;
      Size_In_Bits : ULL;
      Encoding     : DWARF_Type_Encoding_T;
      Flags        : DI_Flags_T) return Metadata_T
     with Post => Present (Create_Basic_Type'Result);
   --  Wrapper for LLVM's DIBuilder::createBasicType that allows a
   --  scope (and location) to be passed in, but also adapts if that
   --  functionality is not available in LLVM.  To this end the caller
   --  must pass both the full name and the short (local) name.

   function Constant_As_Metadata (U : Uint) return Metadata_T
      with Pre => Present (U), Post => Present (Constant_As_Metadata'Result);

   procedure Add_Instruction_Combining_Pass (PM : LLVM.Types.Pass_Manager_T)
      with Import => True, Convention => C,
           External_Name => "Add_Instruction_Combining_Pass";

   function Types_Can_Have_Function_Scope return Boolean;
   --  Return true if the LLVM contains the patch that allows types to
   --  be put in function scope.

   function Types_Can_Have_Dynamic_Offsets return Boolean;
   --  Return true if the LLVM contains the patch that allows types to
   --  have dynamic offsets and sizes.

   function Types_Can_Have_Multiple_Variant_Members return Boolean;
   --  Return true if the LLVM contains the patch that allows types to
   --  have multiple members in a variant part.

   function DI_Expression_Extensions return Boolean;
   --  Return true if LLVM contains the patch that allows DW_OP_rot,
   --  DW_OP_abs, and DW_OP_neg in DIExpression.

   function DI_Subrange_Allows_Member return Boolean;
   --  Return true if LLVM contains the patch that allows
   --  DISubrangeType to refer to a DIDerivedType.

   function DI_Nameless_Basic_Types return Boolean;
   --  Return true if LLVM contains the patch that allows nameless
   --  basic types in the debuginfo.

   function Can_Create_Expression_With_Variable return Boolean;
   --  Return true if LLVM can create a DIVariableExpression; that is,
   --  an expression that can refer to a variable's value.

   function DW_OP_LLVM_arg return uint64_t
     with Import => True, Convention => C,
          External_Name => "Get_DW_OP_LLVM_arg";
   --  Return the value of the corresponding constant from LLVM.  This
   --  is used internally by DIExpression, but is lowered to other
   --  operations during DWARF generation.

   function Create_Global_Variable_Declaration
     (Builder : DI_Builder_T;
      Scope : Metadata_T;
      Name : String;
      Linkage_Name : String;
      File : Metadata_T;
      Line_Number : Physical_Line_Number;
      Ty : Metadata_T;
      Local_To_Unit : Boolean;
      Expr : Metadata_T;
      Decl : Metadata_T;
      Align_In_Bits : Nat) return Metadata_T;

   function Replace_Composite_Elements
     (Builder   : DI_Builder_T;
      Composite : Metadata_T;
      Elements  : Metadata_Array) return Metadata_T;
   --  Wrapper for DIBuilder::replaceArrays that only allows updating
   --  the elements of a composite type.

   function Create_Variant_Part
     (Builder : DI_Builder_T;
      Discriminator : Metadata_T;
      Elements : Metadata_Array) return Metadata_T;
   --  A wrapper for an LLVM DIBuilder method that creates a variant
   --  part.

   function Create_Variant_Member
     (Builder : DI_Builder_T;
      Elements : Metadata_Array;
      Discriminants : Word_Array) return Metadata_T;
   --  A wrapper for an LLVM DIBuilder method that creates a variant
   --  member.

   function Create_Pointer_Type
     (Pointee_Ty    : Metadata_T;
      Size_In_Bits  : ULL;
      Align_In_Bits : Nat) return Metadata_T
     with Pre  => Present (Pointee_Ty),
          Post => Present (Create_Pointer_Type'Result);
   --  A wrapper for an LLVM DIBuilder method that does not pass the
   --  address class.  This allows for somewhat cleaner DWARF than
   --  going via the C API.

   function Create_Member (Builder : DI_Builder_T;
                           Scope : Metadata_T;
                           Name : String;
                           File : Metadata_T;
                           Line_Number : Physical_Line_Number;
                           Size_In_Bits : Metadata_T;
                           Offset_In_Bits : Metadata_T;
                           Ty : Metadata_T;
                           Flags : DI_Flags_T;
                           Is_Bit_Field : Boolean) return Metadata_T;
   --  A wrapper for a couple of LLVM DIBuilder methods.  This allows
   --  the creation of either a member or a bit-field member, using a
   --  (potentially) dynamic offset and size.

   function DI_Create_Struct_Type
     (Scope          : Metadata_T;
      Name           : String;
      File           : Metadata_T;
      Line_Number    : Physical_Line_Number;
      Size_In_Bits   : Metadata_T;
      Align_In_Bits  : Nat;
      Flags          : DI_Flags_T;
      Derived_From   : Metadata_T;
      Elements       : Metadata_Array;
      Run_Time_Lang  : Nat;
      V_Table_Holder : Metadata_T;
      Unique_Id      : String) return Metadata_T;
   --  A wrapper for an LLVM DIBuilder method to create a struct type.
   --  Unlike the C API, this one allows a non-constant bit-size.

   function DI_Create_Expression_With_Variables (Builder : DI_Builder_T;
                                                 Expr : access uint64_t;
                                                 Expr_Len : uint64_t;
                                                 Vars : access Metadata_T;
                                                 Vars_Len : uint64_t)
     return Metadata_T
     with Import => True, Convention => C,
          External_Name => "Create_Expression_With_Variables";

   function DI_Create_Enumerator (Name : String; Value : Uint)
     return Metadata_T
     with Post => Present (DI_Create_Enumerator'Result);
   --  A wrapper for an LLVM DIBuilder method to create a new
   --  enumerator.

end GNATLLVM.Wrapper;
