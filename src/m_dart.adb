with Ada.Command_Line;
with Ada.Text_IO;
with Bench_Plot;
with Build_Functions; use Build_Functions;
with Illustrations;   use Illustrations;
with Core_Tests;      use Core_Tests;
with Scenes;          use Scenes;

procedure M_Dart is

   procedure Parse_Arguments is
      S : Bench_Plot.Strategy_Kind;
   begin
      for I in 1 .. Ada.Command_Line.Argument_Count loop
         if Ada.Command_Line.Argument (I) = "--bench" then
            Set_Benchmark_Mode (True);
         elsif Ada.Command_Line.Argument (I) = "--strategy"
           and then I < Ada.Command_Line.Argument_Count
         then
            if Bench_Plot.Parse_Strategy
                 (Ada.Command_Line.Argument (I + 1), S)
            then
               Bench_Plot.Set_Strategy (S);
            else
               Ada.Text_IO.Put_Line
                 ("Unknown strategy: " & Ada.Command_Line.Argument (I + 1));
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            end if;
         end if;
      end loop;
   end Parse_Arguments;

begin
   Parse_Arguments;

   -- Core_Type_Facts;
   -- Different_Phong_Spheres1;
   -- Different_Phong_Spheres2;
   -- Different_Phong_Spheres3;
   -- Different_Phong_Spheres4;
   Unclipped_Spheres;
   -- CSG_Test;
   -- CSG_Test2;
   -- Transparency_Test2;
   -- Random_Spheres;
   -- Illustration_Backward_Ray_Tracing;
   -- Illustration_Forward_Ray_Tracing;
   -- Illustration_Forward_Ray_Tracing_Problem;
   -- Camera_Viewing_Parameters;
   -- Generic_Test_World;
   -- Coloured_Cones_Comb;
   -- Cones_Comb;
   -- Gallery_II_Nautilus;
   -- Gallery_II_Swirly_Spheres;
   -- Gallery_II_Baseline_Scene1;
   -- Gallery_II_Chess_Board;
   -- Gallery_III_Baseline_Scene1;
   -- Gallery_III_Chess_Board_For_STS;
   -- Gallery_III_Chess_Board;
   -- Gallery_II_Swirly_Spheres;
   -- Gallery_III_Swirly_Spheres;
   -- Gallery_III_Transparency1;
   -- Gallery_III_Transparency2;
   -- Triangle_Test;
   -- Triangle_Test2;

end M_Dart;
