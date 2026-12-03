pragma Warnings (Off);
pragma Ada_95;
pragma Source_File_Name (ada_main, Spec_File_Name => "b__m_dart.ads");
pragma Source_File_Name (ada_main, Body_File_Name => "b__m_dart.adb");
pragma Suppress (Overflow_Check);
with Ada.Exceptions;

package body ada_main is

   E073 : Short_Integer; pragma Import (Ada, E073, "system__os_lib_E");
   E011 : Short_Integer; pragma Import (Ada, E011, "ada__exceptions_E");
   E015 : Short_Integer; pragma Import (Ada, E015, "system__soft_links_E");
   E024 : Short_Integer; pragma Import (Ada, E024, "system__exception_table_E");
   E037 : Short_Integer; pragma Import (Ada, E037, "ada__containers_E");
   E069 : Short_Integer; pragma Import (Ada, E069, "ada__io_exceptions_E");
   E053 : Short_Integer; pragma Import (Ada, E053, "ada__strings_E");
   E055 : Short_Integer; pragma Import (Ada, E055, "ada__strings__maps_E");
   E059 : Short_Integer; pragma Import (Ada, E059, "ada__strings__maps__constants_E");
   E042 : Short_Integer; pragma Import (Ada, E042, "interfaces__c_E");
   E025 : Short_Integer; pragma Import (Ada, E025, "system__exceptions_E");
   E086 : Short_Integer; pragma Import (Ada, E086, "system__object_reader_E");
   E048 : Short_Integer; pragma Import (Ada, E048, "system__dwarf_lines_E");
   E017 : Short_Integer; pragma Import (Ada, E017, "system__soft_links__initialize_E");
   E036 : Short_Integer; pragma Import (Ada, E036, "system__traceback__symbolic_E");
   E173 : Short_Integer; pragma Import (Ada, E173, "ada__numerics_E");
   E105 : Short_Integer; pragma Import (Ada, E105, "ada__strings__utf_encoding_E");
   E113 : Short_Integer; pragma Import (Ada, E113, "ada__tags_E");
   E103 : Short_Integer; pragma Import (Ada, E103, "ada__strings__text_buffers_E");
   E261 : Short_Integer; pragma Import (Ada, E261, "interfaces__c__strings_E");
   E121 : Short_Integer; pragma Import (Ada, E121, "ada__streams_E");
   E136 : Short_Integer; pragma Import (Ada, E136, "system__file_control_block_E");
   E132 : Short_Integer; pragma Import (Ada, E132, "system__finalization_root_E");
   E130 : Short_Integer; pragma Import (Ada, E130, "ada__finalization_E");
   E129 : Short_Integer; pragma Import (Ada, E129, "system__file_io_E");
   E192 : Short_Integer; pragma Import (Ada, E192, "system__storage_pools_E");
   E194 : Short_Integer; pragma Import (Ada, E194, "system__storage_pools__subpools_E");
   E159 : Short_Integer; pragma Import (Ada, E159, "ada__strings__unbounded_E");
   E269 : Short_Integer; pragma Import (Ada, E269, "system__task_info_E");
   E181 : Short_Integer; pragma Import (Ada, E181, "ada__calendar_E");
   E250 : Short_Integer; pragma Import (Ada, E250, "ada__calendar__time_zones_E");
   E255 : Short_Integer; pragma Import (Ada, E255, "ada__real_time_E");
   E119 : Short_Integer; pragma Import (Ada, E119, "ada__text_io_E");
   E289 : Short_Integer; pragma Import (Ada, E289, "system__pool_global_E");
   E179 : Short_Integer; pragma Import (Ada, E179, "system__random_seed_E");
   E209 : Short_Integer; pragma Import (Ada, E209, "core_types_E");
   E140 : Short_Integer; pragma Import (Ada, E140, "m_graphix_E");
   E138 : Short_Integer; pragma Import (Ada, E138, "bench_plot_E");
   E242 : Short_Integer; pragma Import (Ada, E242, "linear_math_E");
   E200 : Short_Integer; pragma Import (Ada, E200, "hitpoints_E");
   E285 : Short_Integer; pragma Import (Ada, E285, "samplers_E");
   E281 : Short_Integer; pragma Import (Ada, E281, "spectra_E");
   E190 : Short_Integer; pragma Import (Ada, E190, "cameras_E");
   E283 : Short_Integer; pragma Import (Ada, E283, "lights_E");
   E287 : Short_Integer; pragma Import (Ada, E287, "materials_E");
   E244 : Short_Integer; pragma Import (Ada, E244, "objects_E");
   E253 : Short_Integer; pragma Import (Ada, E253, "scenes_E");
   E279 : Short_Integer; pragma Import (Ada, E279, "tone_maps_E");
   E198 : Short_Integer; pragma Import (Ada, E198, "tracers_E");
   E246 : Short_Integer; pragma Import (Ada, E246, "utilities_E");
   E295 : Short_Integer; pragma Import (Ada, E295, "shadepoints_E");
   E297 : Short_Integer; pragma Import (Ada, E297, "cameras__pinhole_cameras_E");
   E299 : Short_Integer; pragma Import (Ada, E299, "lights__directionals_E");
   E302 : Short_Integer; pragma Import (Ada, E302, "lights__points_E");
   E304 : Short_Integer; pragma Import (Ada, E304, "materials__lambertian_E");
   E306 : Short_Integer; pragma Import (Ada, E306, "materials__phong_E");
   E308 : Short_Integer; pragma Import (Ada, E308, "materials__reflective_E");
   E310 : Short_Integer; pragma Import (Ada, E310, "materials__transparent_E");
   E314 : Short_Integer; pragma Import (Ada, E314, "objects__csg_objects_E");
   E324 : Short_Integer; pragma Import (Ada, E324, "objects__triangles_E");
   E316 : Short_Integer; pragma Import (Ada, E316, "objects__unit_cones_E");
   E318 : Short_Integer; pragma Import (Ada, E318, "objects__unit_cubes_E");
   E320 : Short_Integer; pragma Import (Ada, E320, "objects__unit_cylinders_E");
   E322 : Short_Integer; pragma Import (Ada, E322, "objects__unit_spheres_E");
   E328 : Short_Integer; pragma Import (Ada, E328, "core_tests_E");
   E312 : Short_Integer; pragma Import (Ada, E312, "objects__compounds_E");
   E326 : Short_Integer; pragma Import (Ada, E326, "samplers__unitsquares_E");
   E172 : Short_Integer; pragma Import (Ada, E172, "build_functions_E");
   E330 : Short_Integer; pragma Import (Ada, E330, "illustrations_E");

   Sec_Default_Sized_Stacks : array (1 .. 1) of aliased System.Secondary_Stack.SS_Stack (System.Parameters.Runtime_Default_Sec_Stack_Size);

   Local_Priority_Specific_Dispatching : constant String := "";
   Local_Interrupt_States : constant String := "";

   Is_Elaborated : Boolean := False;

   procedure finalize_library is
   begin
      E326 := E326 - 1;
      declare
         procedure F1;
         pragma Import (Ada, F1, "samplers__unitsquares__finalize_spec");
      begin
         F1;
      end;
      E322 := E322 - 1;
      declare
         procedure F2;
         pragma Import (Ada, F2, "objects__unit_spheres__finalize_spec");
      begin
         F2;
      end;
      E320 := E320 - 1;
      declare
         procedure F3;
         pragma Import (Ada, F3, "objects__unit_cylinders__finalize_spec");
      begin
         F3;
      end;
      E318 := E318 - 1;
      declare
         procedure F4;
         pragma Import (Ada, F4, "objects__unit_cubes__finalize_spec");
      begin
         F4;
      end;
      E316 := E316 - 1;
      declare
         procedure F5;
         pragma Import (Ada, F5, "objects__unit_cones__finalize_spec");
      begin
         F5;
      end;
      E324 := E324 - 1;
      declare
         procedure F6;
         pragma Import (Ada, F6, "objects__triangles__finalize_spec");
      begin
         F6;
      end;
      E314 := E314 - 1;
      declare
         procedure F7;
         pragma Import (Ada, F7, "objects__csg_objects__finalize_spec");
      begin
         F7;
      end;
      E310 := E310 - 1;
      declare
         procedure F8;
         pragma Import (Ada, F8, "materials__transparent__finalize_spec");
      begin
         F8;
      end;
      E308 := E308 - 1;
      declare
         procedure F9;
         pragma Import (Ada, F9, "materials__reflective__finalize_spec");
      begin
         F9;
      end;
      E306 := E306 - 1;
      declare
         procedure F10;
         pragma Import (Ada, F10, "materials__phong__finalize_spec");
      begin
         F10;
      end;
      E304 := E304 - 1;
      declare
         procedure F11;
         pragma Import (Ada, F11, "materials__lambertian__finalize_spec");
      begin
         F11;
      end;
      E302 := E302 - 1;
      declare
         procedure F12;
         pragma Import (Ada, F12, "lights__points__finalize_spec");
      begin
         F12;
      end;
      E299 := E299 - 1;
      declare
         procedure F13;
         pragma Import (Ada, F13, "lights__directionals__finalize_spec");
      begin
         F13;
      end;
      E297 := E297 - 1;
      declare
         procedure F14;
         pragma Import (Ada, F14, "cameras__pinhole_cameras__finalize_spec");
      begin
         F14;
      end;
      E285 := E285 - 1;
      E244 := E244 - 1;
      E287 := E287 - 1;
      E190 := E190 - 1;
      declare
         procedure F15;
         pragma Import (Ada, F15, "objects__finalize_spec");
      begin
         F15;
      end;
      declare
         procedure F16;
         pragma Import (Ada, F16, "materials__finalize_spec");
      begin
         F16;
      end;
      E283 := E283 - 1;
      declare
         procedure F17;
         pragma Import (Ada, F17, "lights__finalize_spec");
      begin
         F17;
      end;
      declare
         procedure F18;
         pragma Import (Ada, F18, "cameras__finalize_spec");
      begin
         F18;
      end;
      declare
         procedure F19;
         pragma Import (Ada, F19, "samplers__finalize_spec");
      begin
         F19;
      end;
      E289 := E289 - 1;
      declare
         procedure F20;
         pragma Import (Ada, F20, "system__pool_global__finalize_spec");
      begin
         F20;
      end;
      E119 := E119 - 1;
      declare
         procedure F21;
         pragma Import (Ada, F21, "ada__text_io__finalize_spec");
      begin
         F21;
      end;
      E159 := E159 - 1;
      declare
         procedure F22;
         pragma Import (Ada, F22, "ada__strings__unbounded__finalize_spec");
      begin
         F22;
      end;
      E194 := E194 - 1;
      declare
         procedure F23;
         pragma Import (Ada, F23, "system__storage_pools__subpools__finalize_spec");
      begin
         F23;
      end;
      declare
         procedure F24;
         pragma Import (Ada, F24, "system__file_io__finalize_body");
      begin
         E129 := E129 - 1;
         F24;
      end;
      declare
         procedure Reraise_Library_Exception_If_Any;
            pragma Import (Ada, Reraise_Library_Exception_If_Any, "__gnat_reraise_library_exception_if_any");
      begin
         Reraise_Library_Exception_If_Any;
      end;
   end finalize_library;

   procedure adafinal is
      procedure s_stalib_adafinal;
      pragma Import (Ada, s_stalib_adafinal, "system__standard_library__adafinal");

      procedure Runtime_Finalize;
      pragma Import (C, Runtime_Finalize, "__gnat_runtime_finalize");

   begin
      if not Is_Elaborated then
         return;
      end if;
      Is_Elaborated := False;
      Runtime_Finalize;
      s_stalib_adafinal;
   end adafinal;

   type No_Param_Proc is access procedure;
   pragma Favor_Top_Level (No_Param_Proc);

   procedure adainit is
      Main_Priority : Integer;
      pragma Import (C, Main_Priority, "__gl_main_priority");
      Time_Slice_Value : Integer;
      pragma Import (C, Time_Slice_Value, "__gl_time_slice_val");
      WC_Encoding : Character;
      pragma Import (C, WC_Encoding, "__gl_wc_encoding");
      Locking_Policy : Character;
      pragma Import (C, Locking_Policy, "__gl_locking_policy");
      Queuing_Policy : Character;
      pragma Import (C, Queuing_Policy, "__gl_queuing_policy");
      Task_Dispatching_Policy : Character;
      pragma Import (C, Task_Dispatching_Policy, "__gl_task_dispatching_policy");
      Priority_Specific_Dispatching : System.Address;
      pragma Import (C, Priority_Specific_Dispatching, "__gl_priority_specific_dispatching");
      Num_Specific_Dispatching : Integer;
      pragma Import (C, Num_Specific_Dispatching, "__gl_num_specific_dispatching");
      Main_CPU : Integer;
      pragma Import (C, Main_CPU, "__gl_main_cpu");
      Interrupt_States : System.Address;
      pragma Import (C, Interrupt_States, "__gl_interrupt_states");
      Num_Interrupt_States : Integer;
      pragma Import (C, Num_Interrupt_States, "__gl_num_interrupt_states");
      Unreserve_All_Interrupts : Integer;
      pragma Import (C, Unreserve_All_Interrupts, "__gl_unreserve_all_interrupts");
      Exception_Tracebacks : Integer;
      pragma Import (C, Exception_Tracebacks, "__gl_exception_tracebacks");
      Exception_Tracebacks_Symbolic : Integer;
      pragma Import (C, Exception_Tracebacks_Symbolic, "__gl_exception_tracebacks_symbolic");
      Detect_Blocking : Integer;
      pragma Import (C, Detect_Blocking, "__gl_detect_blocking");
      Default_Stack_Size : Integer;
      pragma Import (C, Default_Stack_Size, "__gl_default_stack_size");
      Default_Secondary_Stack_Size : System.Parameters.Size_Type;
      pragma Import (C, Default_Secondary_Stack_Size, "__gnat_default_ss_size");
      Bind_Env_Addr : System.Address;
      pragma Import (C, Bind_Env_Addr, "__gl_bind_env_addr");
      Interrupts_Default_To_System : Integer;
      pragma Import (C, Interrupts_Default_To_System, "__gl_interrupts_default_to_system");

      procedure Runtime_Initialize (Install_Handler : Integer);
      pragma Import (C, Runtime_Initialize, "__gnat_runtime_initialize");

      procedure Tasking_Runtime_Initialize;
      pragma Import (C, Tasking_Runtime_Initialize, "__gnat_tasking_runtime_initialize");

      Finalize_Library_Objects : No_Param_Proc;
      pragma Import (C, Finalize_Library_Objects, "__gnat_finalize_library_objects");
      Binder_Sec_Stacks_Count : Natural;
      pragma Import (Ada, Binder_Sec_Stacks_Count, "__gnat_binder_ss_count");
      Default_Sized_SS_Pool : System.Address;
      pragma Import (Ada, Default_Sized_SS_Pool, "__gnat_default_ss_pool");

   begin
      if Is_Elaborated then
         return;
      end if;
      Is_Elaborated := True;
      Main_Priority := -1;
      Time_Slice_Value := -1;
      WC_Encoding := '8';
      Locking_Policy := ' ';
      Queuing_Policy := ' ';
      Task_Dispatching_Policy := ' ';
      Priority_Specific_Dispatching :=
        Local_Priority_Specific_Dispatching'Address;
      Num_Specific_Dispatching := 0;
      Main_CPU := -1;
      Interrupt_States := Local_Interrupt_States'Address;
      Num_Interrupt_States := 0;
      Unreserve_All_Interrupts := 0;
      Exception_Tracebacks := 1;
      Exception_Tracebacks_Symbolic := 1;
      Detect_Blocking := 0;
      Default_Stack_Size := -1;

      ada_main'Elab_Body;
      Default_Secondary_Stack_Size := System.Parameters.Runtime_Default_Sec_Stack_Size;
      Binder_Sec_Stacks_Count := 1;
      Default_Sized_SS_Pool := Sec_Default_Sized_Stacks'Address;

      Runtime_Initialize (1);
      Tasking_Runtime_Initialize;

      Finalize_Library_Objects := finalize_library'access;

      Ada.Exceptions'Elab_Spec;
      System.Soft_Links'Elab_Spec;
      System.Exception_Table'Elab_Body;
      E024 := E024 + 1;
      Ada.Containers'Elab_Spec;
      E037 := E037 + 1;
      Ada.Io_Exceptions'Elab_Spec;
      E069 := E069 + 1;
      Ada.Strings'Elab_Spec;
      E053 := E053 + 1;
      Ada.Strings.Maps'Elab_Spec;
      E055 := E055 + 1;
      Ada.Strings.Maps.Constants'Elab_Spec;
      E059 := E059 + 1;
      Interfaces.C'Elab_Spec;
      E042 := E042 + 1;
      System.Exceptions'Elab_Spec;
      E025 := E025 + 1;
      System.Object_Reader'Elab_Spec;
      E086 := E086 + 1;
      System.Dwarf_Lines'Elab_Spec;
      E048 := E048 + 1;
      System.Os_Lib'Elab_Body;
      E073 := E073 + 1;
      System.Soft_Links.Initialize'Elab_Body;
      E017 := E017 + 1;
      E015 := E015 + 1;
      System.Traceback.Symbolic'Elab_Body;
      E036 := E036 + 1;
      E011 := E011 + 1;
      Ada.Numerics'Elab_Spec;
      E173 := E173 + 1;
      Ada.Strings.Utf_Encoding'Elab_Spec;
      E105 := E105 + 1;
      Ada.Tags'Elab_Spec;
      Ada.Tags'Elab_Body;
      E113 := E113 + 1;
      Ada.Strings.Text_Buffers'Elab_Spec;
      E103 := E103 + 1;
      Interfaces.C.Strings'Elab_Spec;
      E261 := E261 + 1;
      Ada.Streams'Elab_Spec;
      E121 := E121 + 1;
      System.File_Control_Block'Elab_Spec;
      E136 := E136 + 1;
      System.Finalization_Root'Elab_Spec;
      E132 := E132 + 1;
      Ada.Finalization'Elab_Spec;
      E130 := E130 + 1;
      System.File_Io'Elab_Body;
      E129 := E129 + 1;
      System.Storage_Pools'Elab_Spec;
      E192 := E192 + 1;
      System.Storage_Pools.Subpools'Elab_Spec;
      E194 := E194 + 1;
      Ada.Strings.Unbounded'Elab_Spec;
      E159 := E159 + 1;
      System.Task_Info'Elab_Spec;
      E269 := E269 + 1;
      Ada.Calendar'Elab_Spec;
      Ada.Calendar'Elab_Body;
      E181 := E181 + 1;
      Ada.Calendar.Time_Zones'Elab_Spec;
      E250 := E250 + 1;
      Ada.Real_Time'Elab_Spec;
      Ada.Real_Time'Elab_Body;
      E255 := E255 + 1;
      Ada.Text_Io'Elab_Spec;
      Ada.Text_Io'Elab_Body;
      E119 := E119 + 1;
      System.Pool_Global'Elab_Spec;
      E289 := E289 + 1;
      System.Random_Seed'Elab_Body;
      E179 := E179 + 1;
      E209 := E209 + 1;
      E140 := E140 + 1;
      E138 := E138 + 1;
      E242 := E242 + 1;
      Hitpoints'Elab_Spec;
      E200 := E200 + 1;
      Samplers'Elab_Spec;
      Cameras'Elab_Spec;
      Lights'Elab_Spec;
      Lights'Elab_Body;
      E283 := E283 + 1;
      Materials'Elab_Spec;
      Objects'Elab_Spec;
      Scenes'Elab_Spec;
      E246 := E246 + 1;
      Cameras'Elab_Body;
      E190 := E190 + 1;
      Materials'Elab_Body;
      E287 := E287 + 1;
      Objects'Elab_Body;
      E244 := E244 + 1;
      E253 := E253 + 1;
      E295 := E295 + 1;
      Samplers'Elab_Body;
      E285 := E285 + 1;
      E281 := E281 + 1;
      E279 := E279 + 1;
      E198 := E198 + 1;
      Cameras.Pinhole_Cameras'Elab_Spec;
      Cameras.Pinhole_Cameras'Elab_Body;
      E297 := E297 + 1;
      Lights.Directionals'Elab_Spec;
      Lights.Directionals'Elab_Body;
      E299 := E299 + 1;
      Lights.Points'Elab_Spec;
      Lights.Points'Elab_Body;
      E302 := E302 + 1;
      Materials.Lambertian'Elab_Spec;
      Materials.Lambertian'Elab_Body;
      E304 := E304 + 1;
      Materials.Phong'Elab_Spec;
      Materials.Phong'Elab_Body;
      E306 := E306 + 1;
      Materials.Reflective'Elab_Spec;
      Materials.Reflective'Elab_Body;
      E308 := E308 + 1;
      Materials.Transparent'Elab_Spec;
      Materials.Transparent'Elab_Body;
      E310 := E310 + 1;
      Objects.Csg_Objects'Elab_Spec;
      Objects.Csg_Objects'Elab_Body;
      E314 := E314 + 1;
      Objects.Triangles'Elab_Spec;
      Objects.Triangles'Elab_Body;
      E324 := E324 + 1;
      Objects.Unit_Cones'Elab_Spec;
      Objects.Unit_Cones'Elab_Body;
      E316 := E316 + 1;
      Objects.Unit_Cubes'Elab_Spec;
      Objects.Unit_Cubes'Elab_Body;
      E318 := E318 + 1;
      Objects.Unit_Cylinders'Elab_Spec;
      Objects.Unit_Cylinders'Elab_Body;
      E320 := E320 + 1;
      Objects.Unit_Spheres'Elab_Spec;
      Objects.Unit_Spheres'Elab_Body;
      E322 := E322 + 1;
      E328 := E328 + 1;
      E312 := E312 + 1;
      Samplers.Unitsquares'Elab_Spec;
      Samplers.Unitsquares'Elab_Body;
      E326 := E326 + 1;
      E172 := E172 + 1;
      E330 := E330 + 1;
   end adainit;

   procedure Ada_Main_Program;
   pragma Import (Ada, Ada_Main_Program, "_ada_m_dart");

   function main
     (argc : Integer;
      argv : System.Address;
      envp : System.Address)
      return Integer
   is
      procedure Initialize (Addr : System.Address);
      pragma Import (C, Initialize, "__gnat_initialize");

      procedure Finalize;
      pragma Import (C, Finalize, "__gnat_finalize");
      SEH : aliased array (1 .. 2) of Integer;

      Ensure_Reference : aliased System.Address := Ada_Main_Program_Name'Address;
      pragma Volatile (Ensure_Reference);

   begin
      if gnat_argc = 0 then
         gnat_argc := argc;
         gnat_argv := argv;
      end if;
      gnat_envp := envp;

      Initialize (SEH'Address);
      adainit;
      Ada_Main_Program;
      adafinal;
      Finalize;
      return (gnat_exit_status);
   end;

--  BEGIN Object file/option list
   --   D:\Dev\Ada\M_Dart\obj\release\core_types.o
   --   D:\Dev\Ada\M_Dart\obj\release\large_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\release\bench_plot.o
   --   D:\Dev\Ada\M_Dart\obj\release\normal_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\release\small_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\release\linear_math.o
   --   D:\Dev\Ada\M_Dart\obj\release\hitpoints.o
   --   D:\Dev\Ada\M_Dart\obj\release\lights.o
   --   D:\Dev\Ada\M_Dart\obj\release\utilities.o
   --   D:\Dev\Ada\M_Dart\obj\release\cameras.o
   --   D:\Dev\Ada\M_Dart\obj\release\materials.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects.o
   --   D:\Dev\Ada\M_Dart\obj\release\scenes.o
   --   D:\Dev\Ada\M_Dart\obj\release\shadepoints.o
   --   D:\Dev\Ada\M_Dart\obj\release\samplers.o
   --   D:\Dev\Ada\M_Dart\obj\release\spectra.o
   --   D:\Dev\Ada\M_Dart\obj\release\tone_maps.o
   --   D:\Dev\Ada\M_Dart\obj\release\tracers.o
   --   D:\Dev\Ada\M_Dart\obj\release\cameras-pinhole_cameras.o
   --   D:\Dev\Ada\M_Dart\obj\release\lights-directionals.o
   --   D:\Dev\Ada\M_Dart\obj\release\lights-points.o
   --   D:\Dev\Ada\M_Dart\obj\release\materials-lambertian.o
   --   D:\Dev\Ada\M_Dart\obj\release\materials-phong.o
   --   D:\Dev\Ada\M_Dart\obj\release\materials-reflective.o
   --   D:\Dev\Ada\M_Dart\obj\release\materials-transparent.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-csg_objects.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-triangles.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-unit_cones.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-unit_cubes.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-unit_cylinders.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-unit_spheres.o
   --   D:\Dev\Ada\M_Dart\obj\release\core_tests.o
   --   D:\Dev\Ada\M_Dart\obj\release\objects-compounds.o
   --   D:\Dev\Ada\M_Dart\obj\release\samplers-unitsquares.o
   --   D:\Dev\Ada\M_Dart\obj\release\build_functions.o
   --   D:\Dev\Ada\M_Dart\obj\release\illustrations.o
   --   D:\Dev\Ada\M_Dart\obj\release\m_dart.o
   --   -L.\
   --   -LD:\Dev\Ada\M_Dart\obj\release\
   --   -LD:\Dev\Ada\M_GraphiX\lib\
   --   -LC:\users\mlaban\appdata\local\alire\cache\toolchains\gnat_native_16.1.0_bbd69633\lib\gcc\x86_64-w64-mingw32\16.1.0\adalib\
   --   -LC:/users/mlaban/appdata/local/alire/cache/toolchains/gnat_native_16.1.0_bbd69633/lib/gcc/x86_64-w64-mingw32/16.1.0/adalib/
   --   -static
   --   -lgnarl
   --   -lgnat
   --   -Xlinker
   --   --stack=0x800000,0x1000
   --   -mthreads
   --   -lm
   --   -Wl,--stack=0x2000000
--  END Object file/option list   

end ada_main;
