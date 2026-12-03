pragma Warnings (Off);
pragma Ada_95;
pragma Source_File_Name (ada_main, Spec_File_Name => "b__m_dart.ads");
pragma Source_File_Name (ada_main, Body_File_Name => "b__m_dart.adb");
pragma Suppress (Overflow_Check);
with Ada.Exceptions;

package body ada_main is

   E075 : Short_Integer; pragma Import (Ada, E075, "system__os_lib_E");
   E010 : Short_Integer; pragma Import (Ada, E010, "ada__exceptions_E");
   E015 : Short_Integer; pragma Import (Ada, E015, "system__soft_links_E");
   E026 : Short_Integer; pragma Import (Ada, E026, "system__exception_table_E");
   E039 : Short_Integer; pragma Import (Ada, E039, "ada__containers_E");
   E071 : Short_Integer; pragma Import (Ada, E071, "ada__io_exceptions_E");
   E055 : Short_Integer; pragma Import (Ada, E055, "ada__strings_E");
   E057 : Short_Integer; pragma Import (Ada, E057, "ada__strings__maps_E");
   E061 : Short_Integer; pragma Import (Ada, E061, "ada__strings__maps__constants_E");
   E044 : Short_Integer; pragma Import (Ada, E044, "interfaces__c_E");
   E027 : Short_Integer; pragma Import (Ada, E027, "system__exceptions_E");
   E088 : Short_Integer; pragma Import (Ada, E088, "system__object_reader_E");
   E050 : Short_Integer; pragma Import (Ada, E050, "system__dwarf_lines_E");
   E022 : Short_Integer; pragma Import (Ada, E022, "system__soft_links__initialize_E");
   E038 : Short_Integer; pragma Import (Ada, E038, "system__traceback__symbolic_E");
   E153 : Short_Integer; pragma Import (Ada, E153, "ada__numerics_E");
   E111 : Short_Integer; pragma Import (Ada, E111, "ada__strings__utf_encoding_E");
   E119 : Short_Integer; pragma Import (Ada, E119, "ada__tags_E");
   E109 : Short_Integer; pragma Import (Ada, E109, "ada__strings__text_buffers_E");
   E107 : Short_Integer; pragma Import (Ada, E107, "ada__streams_E");
   E138 : Short_Integer; pragma Import (Ada, E138, "system__file_control_block_E");
   E134 : Short_Integer; pragma Import (Ada, E134, "system__finalization_root_E");
   E132 : Short_Integer; pragma Import (Ada, E132, "ada__finalization_E");
   E131 : Short_Integer; pragma Import (Ada, E131, "system__file_io_E");
   E174 : Short_Integer; pragma Import (Ada, E174, "system__storage_pools_E");
   E176 : Short_Integer; pragma Import (Ada, E176, "system__storage_pools__subpools_E");
   E241 : Short_Integer; pragma Import (Ada, E241, "ada__strings__unbounded_E");
   E161 : Short_Integer; pragma Import (Ada, E161, "ada__calendar_E");
   E234 : Short_Integer; pragma Import (Ada, E234, "ada__calendar__time_zones_E");
   E105 : Short_Integer; pragma Import (Ada, E105, "ada__text_io_E");
   E261 : Short_Integer; pragma Import (Ada, E261, "system__pool_global_E");
   E159 : Short_Integer; pragma Import (Ada, E159, "system__random_seed_E");
   E191 : Short_Integer; pragma Import (Ada, E191, "core_types_E");
   E239 : Short_Integer; pragma Import (Ada, E239, "m_graphix_E");
   E225 : Short_Integer; pragma Import (Ada, E225, "linear_math_E");
   E182 : Short_Integer; pragma Import (Ada, E182, "hitpoints_E");
   E257 : Short_Integer; pragma Import (Ada, E257, "samplers_E");
   E253 : Short_Integer; pragma Import (Ada, E253, "spectra_E");
   E170 : Short_Integer; pragma Import (Ada, E170, "cameras_E");
   E255 : Short_Integer; pragma Import (Ada, E255, "lights_E");
   E259 : Short_Integer; pragma Import (Ada, E259, "materials_E");
   E227 : Short_Integer; pragma Import (Ada, E227, "objects_E");
   E237 : Short_Integer; pragma Import (Ada, E237, "scenes_E");
   E251 : Short_Integer; pragma Import (Ada, E251, "tone_maps_E");
   E180 : Short_Integer; pragma Import (Ada, E180, "tracers_E");
   E230 : Short_Integer; pragma Import (Ada, E230, "utilities_E");
   E267 : Short_Integer; pragma Import (Ada, E267, "shadepoints_E");
   E269 : Short_Integer; pragma Import (Ada, E269, "cameras__pinhole_cameras_E");
   E271 : Short_Integer; pragma Import (Ada, E271, "lights__directionals_E");
   E274 : Short_Integer; pragma Import (Ada, E274, "lights__points_E");
   E276 : Short_Integer; pragma Import (Ada, E276, "materials__lambertian_E");
   E278 : Short_Integer; pragma Import (Ada, E278, "materials__phong_E");
   E280 : Short_Integer; pragma Import (Ada, E280, "materials__reflective_E");
   E282 : Short_Integer; pragma Import (Ada, E282, "materials__transparent_E");
   E286 : Short_Integer; pragma Import (Ada, E286, "objects__csg_objects_E");
   E296 : Short_Integer; pragma Import (Ada, E296, "objects__triangles_E");
   E288 : Short_Integer; pragma Import (Ada, E288, "objects__unit_cones_E");
   E290 : Short_Integer; pragma Import (Ada, E290, "objects__unit_cubes_E");
   E292 : Short_Integer; pragma Import (Ada, E292, "objects__unit_cylinders_E");
   E294 : Short_Integer; pragma Import (Ada, E294, "objects__unit_spheres_E");
   E300 : Short_Integer; pragma Import (Ada, E300, "core_tests_E");
   E284 : Short_Integer; pragma Import (Ada, E284, "objects__compounds_E");
   E298 : Short_Integer; pragma Import (Ada, E298, "samplers__unitsquares_E");
   E005 : Short_Integer; pragma Import (Ada, E005, "build_functions_E");
   E302 : Short_Integer; pragma Import (Ada, E302, "illustrations_E");

   Sec_Default_Sized_Stacks : array (1 .. 1) of aliased System.Secondary_Stack.SS_Stack (System.Parameters.Runtime_Default_Sec_Stack_Size);

   Local_Priority_Specific_Dispatching : constant String := "";
   Local_Interrupt_States : constant String := "";

   Is_Elaborated : Boolean := False;

   procedure finalize_library is
   begin
      E298 := E298 - 1;
      declare
         procedure F1;
         pragma Import (Ada, F1, "samplers__unitsquares__finalize_spec");
      begin
         F1;
      end;
      E294 := E294 - 1;
      declare
         procedure F2;
         pragma Import (Ada, F2, "objects__unit_spheres__finalize_spec");
      begin
         F2;
      end;
      E292 := E292 - 1;
      declare
         procedure F3;
         pragma Import (Ada, F3, "objects__unit_cylinders__finalize_spec");
      begin
         F3;
      end;
      E290 := E290 - 1;
      declare
         procedure F4;
         pragma Import (Ada, F4, "objects__unit_cubes__finalize_spec");
      begin
         F4;
      end;
      E288 := E288 - 1;
      declare
         procedure F5;
         pragma Import (Ada, F5, "objects__unit_cones__finalize_spec");
      begin
         F5;
      end;
      E296 := E296 - 1;
      declare
         procedure F6;
         pragma Import (Ada, F6, "objects__triangles__finalize_spec");
      begin
         F6;
      end;
      E286 := E286 - 1;
      declare
         procedure F7;
         pragma Import (Ada, F7, "objects__csg_objects__finalize_spec");
      begin
         F7;
      end;
      E282 := E282 - 1;
      declare
         procedure F8;
         pragma Import (Ada, F8, "materials__transparent__finalize_spec");
      begin
         F8;
      end;
      E280 := E280 - 1;
      declare
         procedure F9;
         pragma Import (Ada, F9, "materials__reflective__finalize_spec");
      begin
         F9;
      end;
      E278 := E278 - 1;
      declare
         procedure F10;
         pragma Import (Ada, F10, "materials__phong__finalize_spec");
      begin
         F10;
      end;
      E276 := E276 - 1;
      declare
         procedure F11;
         pragma Import (Ada, F11, "materials__lambertian__finalize_spec");
      begin
         F11;
      end;
      E274 := E274 - 1;
      declare
         procedure F12;
         pragma Import (Ada, F12, "lights__points__finalize_spec");
      begin
         F12;
      end;
      E271 := E271 - 1;
      declare
         procedure F13;
         pragma Import (Ada, F13, "lights__directionals__finalize_spec");
      begin
         F13;
      end;
      E269 := E269 - 1;
      declare
         procedure F14;
         pragma Import (Ada, F14, "cameras__pinhole_cameras__finalize_spec");
      begin
         F14;
      end;
      E257 := E257 - 1;
      E227 := E227 - 1;
      E259 := E259 - 1;
      E170 := E170 - 1;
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
      E255 := E255 - 1;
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
      E261 := E261 - 1;
      declare
         procedure F20;
         pragma Import (Ada, F20, "system__pool_global__finalize_spec");
      begin
         F20;
      end;
      E105 := E105 - 1;
      declare
         procedure F21;
         pragma Import (Ada, F21, "ada__text_io__finalize_spec");
      begin
         F21;
      end;
      E241 := E241 - 1;
      declare
         procedure F22;
         pragma Import (Ada, F22, "ada__strings__unbounded__finalize_spec");
      begin
         F22;
      end;
      E176 := E176 - 1;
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
         E131 := E131 - 1;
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

      Finalize_Library_Objects := finalize_library'access;

      Ada.Exceptions'Elab_Spec;
      System.Soft_Links'Elab_Spec;
      System.Exception_Table'Elab_Body;
      E026 := E026 + 1;
      Ada.Containers'Elab_Spec;
      E039 := E039 + 1;
      Ada.Io_Exceptions'Elab_Spec;
      E071 := E071 + 1;
      Ada.Strings'Elab_Spec;
      E055 := E055 + 1;
      Ada.Strings.Maps'Elab_Spec;
      E057 := E057 + 1;
      Ada.Strings.Maps.Constants'Elab_Spec;
      E061 := E061 + 1;
      Interfaces.C'Elab_Spec;
      E044 := E044 + 1;
      System.Exceptions'Elab_Spec;
      E027 := E027 + 1;
      System.Object_Reader'Elab_Spec;
      E088 := E088 + 1;
      System.Dwarf_Lines'Elab_Spec;
      E050 := E050 + 1;
      System.Os_Lib'Elab_Body;
      E075 := E075 + 1;
      System.Soft_Links.Initialize'Elab_Body;
      E022 := E022 + 1;
      E015 := E015 + 1;
      System.Traceback.Symbolic'Elab_Body;
      E038 := E038 + 1;
      E010 := E010 + 1;
      Ada.Numerics'Elab_Spec;
      E153 := E153 + 1;
      Ada.Strings.Utf_Encoding'Elab_Spec;
      E111 := E111 + 1;
      Ada.Tags'Elab_Spec;
      Ada.Tags'Elab_Body;
      E119 := E119 + 1;
      Ada.Strings.Text_Buffers'Elab_Spec;
      E109 := E109 + 1;
      Ada.Streams'Elab_Spec;
      E107 := E107 + 1;
      System.File_Control_Block'Elab_Spec;
      E138 := E138 + 1;
      System.Finalization_Root'Elab_Spec;
      E134 := E134 + 1;
      Ada.Finalization'Elab_Spec;
      E132 := E132 + 1;
      System.File_Io'Elab_Body;
      E131 := E131 + 1;
      System.Storage_Pools'Elab_Spec;
      E174 := E174 + 1;
      System.Storage_Pools.Subpools'Elab_Spec;
      E176 := E176 + 1;
      Ada.Strings.Unbounded'Elab_Spec;
      E241 := E241 + 1;
      Ada.Calendar'Elab_Spec;
      Ada.Calendar'Elab_Body;
      E161 := E161 + 1;
      Ada.Calendar.Time_Zones'Elab_Spec;
      E234 := E234 + 1;
      Ada.Text_Io'Elab_Spec;
      Ada.Text_Io'Elab_Body;
      E105 := E105 + 1;
      System.Pool_Global'Elab_Spec;
      E261 := E261 + 1;
      System.Random_Seed'Elab_Body;
      E159 := E159 + 1;
      E191 := E191 + 1;
      E239 := E239 + 1;
      E225 := E225 + 1;
      Hitpoints'Elab_Spec;
      E182 := E182 + 1;
      Samplers'Elab_Spec;
      Cameras'Elab_Spec;
      Lights'Elab_Spec;
      Lights'Elab_Body;
      E255 := E255 + 1;
      Materials'Elab_Spec;
      Objects'Elab_Spec;
      Scenes'Elab_Spec;
      E230 := E230 + 1;
      Cameras'Elab_Body;
      E170 := E170 + 1;
      Materials'Elab_Body;
      E259 := E259 + 1;
      Objects'Elab_Body;
      E227 := E227 + 1;
      E237 := E237 + 1;
      E267 := E267 + 1;
      Samplers'Elab_Body;
      E257 := E257 + 1;
      E253 := E253 + 1;
      E251 := E251 + 1;
      E180 := E180 + 1;
      Cameras.Pinhole_Cameras'Elab_Spec;
      Cameras.Pinhole_Cameras'Elab_Body;
      E269 := E269 + 1;
      Lights.Directionals'Elab_Spec;
      Lights.Directionals'Elab_Body;
      E271 := E271 + 1;
      Lights.Points'Elab_Spec;
      Lights.Points'Elab_Body;
      E274 := E274 + 1;
      Materials.Lambertian'Elab_Spec;
      Materials.Lambertian'Elab_Body;
      E276 := E276 + 1;
      Materials.Phong'Elab_Spec;
      Materials.Phong'Elab_Body;
      E278 := E278 + 1;
      Materials.Reflective'Elab_Spec;
      Materials.Reflective'Elab_Body;
      E280 := E280 + 1;
      Materials.Transparent'Elab_Spec;
      Materials.Transparent'Elab_Body;
      E282 := E282 + 1;
      Objects.Csg_Objects'Elab_Spec;
      Objects.Csg_Objects'Elab_Body;
      E286 := E286 + 1;
      Objects.Triangles'Elab_Spec;
      Objects.Triangles'Elab_Body;
      E296 := E296 + 1;
      Objects.Unit_Cones'Elab_Spec;
      Objects.Unit_Cones'Elab_Body;
      E288 := E288 + 1;
      Objects.Unit_Cubes'Elab_Spec;
      Objects.Unit_Cubes'Elab_Body;
      E290 := E290 + 1;
      Objects.Unit_Cylinders'Elab_Spec;
      Objects.Unit_Cylinders'Elab_Body;
      E292 := E292 + 1;
      Objects.Unit_Spheres'Elab_Spec;
      Objects.Unit_Spheres'Elab_Body;
      E294 := E294 + 1;
      E300 := E300 + 1;
      E284 := E284 + 1;
      Samplers.Unitsquares'Elab_Spec;
      Samplers.Unitsquares'Elab_Body;
      E298 := E298 + 1;
      E005 := E005 + 1;
      E302 := E302 + 1;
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
   --   D:\Dev\Ada\M_Dart\obj\development\core_types.o
   --   D:\Dev\Ada\M_Dart\obj\development\large_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\development\normal_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\development\small_float_functions.o
   --   D:\Dev\Ada\M_Dart\obj\development\linear_math.o
   --   D:\Dev\Ada\M_Dart\obj\development\hitpoints.o
   --   D:\Dev\Ada\M_Dart\obj\development\lights.o
   --   D:\Dev\Ada\M_Dart\obj\development\utilities.o
   --   D:\Dev\Ada\M_Dart\obj\development\cameras.o
   --   D:\Dev\Ada\M_Dart\obj\development\materials.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects.o
   --   D:\Dev\Ada\M_Dart\obj\development\scenes.o
   --   D:\Dev\Ada\M_Dart\obj\development\shadepoints.o
   --   D:\Dev\Ada\M_Dart\obj\development\samplers.o
   --   D:\Dev\Ada\M_Dart\obj\development\spectra.o
   --   D:\Dev\Ada\M_Dart\obj\development\tone_maps.o
   --   D:\Dev\Ada\M_Dart\obj\development\tracers.o
   --   D:\Dev\Ada\M_Dart\obj\development\cameras-pinhole_cameras.o
   --   D:\Dev\Ada\M_Dart\obj\development\lights-directionals.o
   --   D:\Dev\Ada\M_Dart\obj\development\lights-points.o
   --   D:\Dev\Ada\M_Dart\obj\development\materials-lambertian.o
   --   D:\Dev\Ada\M_Dart\obj\development\materials-phong.o
   --   D:\Dev\Ada\M_Dart\obj\development\materials-reflective.o
   --   D:\Dev\Ada\M_Dart\obj\development\materials-transparent.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-csg_objects.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-triangles.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-unit_cones.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-unit_cubes.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-unit_cylinders.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-unit_spheres.o
   --   D:\Dev\Ada\M_Dart\obj\development\core_tests.o
   --   D:\Dev\Ada\M_Dart\obj\development\objects-compounds.o
   --   D:\Dev\Ada\M_Dart\obj\development\samplers-unitsquares.o
   --   D:\Dev\Ada\M_Dart\obj\development\build_functions.o
   --   D:\Dev\Ada\M_Dart\obj\development\illustrations.o
   --   D:\Dev\Ada\M_Dart\obj\development\m_dart.o
   --   -L.\
   --   -LD:\Dev\Ada\M_Dart\obj\development\
   --   -LD:\Dev\Ada\M_GraphiX\lib\
   --   -LC:\users\mlaban\appdata\local\alire\cache\toolchains\gnat_native_16.1.0_bbd69633\lib\gcc\x86_64-w64-mingw32\16.1.0\adalib\
   --   -LC:/users/mlaban/appdata/local/alire/cache/toolchains/gnat_native_16.1.0_bbd69633/lib/gcc/x86_64-w64-mingw32/16.1.0/adalib/
   --   -static
   --   -lgnat
   --   -lm
   --   -Wl,--stack=0x2000000
--  END Object file/option list   

end ada_main;
