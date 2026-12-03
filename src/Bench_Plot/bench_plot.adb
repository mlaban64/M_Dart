with Ada.Characters.Handling;

package body Bench_Plot is

   Current  : Strategy_Kind := Default_Strategy;
   Presents : Natural := 0;

   procedure Set_Strategy (S : in Strategy_Kind) is
   begin
      Current := S;
   end Set_Strategy;

   function Strategy return Strategy_Kind is (Current);

   function Parse_Strategy (Name : in String; S : out Strategy_Kind) return Boolean is
      N : constant String := Ada.Characters.Handling.To_Lower (Name);
   begin
      if N = "none" then
         S := None;
      elsif N = "pixel" then
         S := Pixel;
      elsif N = "row" then
         S := Row;
      elsif N = "band2" then
         S := Band_2;
      elsif N = "band4" then
         S := Band_4;
      elsif N = "band8" then
         S := Band_8;
      elsif N = "band16" then
         S := Band_16;
      elsif N = "band32" then
         S := Band_32;
      elsif N = "last" then
         S := Last_Row;
      else
         return False;
      end if;
      return True;
   end Parse_Strategy;

   function Strategy_Name (S : in Strategy_Kind) return String is
   begin
      case S is
         when None                 => return "none";
         when Pixel                => return "pixel";
         when Row                  => return "row";
         when Band_2               => return "band2";
         when Band_4               => return "band4";
         when Band_8               => return "band8";
         when Band_16              => return "band16";
         when Band_32              => return "band32";
         when Last_Row             => return "last";
      end case;
   end Strategy_Name;

   procedure Reset_Presents is
   begin
      Presents := 0;
   end Reset_Presents;

   function Present_Count return Natural is (Presents);

   function Rows_Per_Present (S : in Strategy_Kind) return Natural is
   begin
      case S is
         when None | Pixel | Last_Row => return 0;
         when Row                     => return 1;
         when Band_2                  => return 2;
         when Band_4                  => return 4;
         when Band_8                  => return 8;
         when Band_16                 => return 16;
         when Band_32                 => return 32;
      end case;
   end Rows_Per_Present;

   procedure Plot_Radiance (X, Y : in Integer; R, G, B : in Float) is
   begin
      case Current is
         when None =>
            null;
         when Pixel =>
            Set_Pixel_With_Buffer_Radiance (X, Y, R, G, B);
            Presents := Presents + 1;
         when others =>
            Set_Pixel_With_Buffer_Radiance_No_Flush (X, Y, R, G, B);
      end case;
   end Plot_Radiance;

   procedure Plot_Color (X, Y, R, G, B : in Integer) is
   begin
      case Current is
         when None =>
            null;
         when Pixel =>
            Set_Pixel_With_Buffer (X, Y, R, G, B);
            Presents := Presents + 1;
         when others =>
            Set_Pixel_With_Buffer_No_Flush (X, Y, R, G, B);
      end case;
   end Plot_Color;

   procedure Row_Done (Y : in Integer) is
      Rows : constant Natural := Rows_Per_Present (Current);
   begin
      if Rows > 0 and then (Y + 1) mod Rows = 0 then
         GfxLib_FlushWindow;
         Presents := Presents + 1;
      end if;
   end Row_Done;

   procedure Image_Done is
   begin
      case Current is
         when None | Pixel =>
            null;
         when others =>
            GfxLib_FlushWindow;
            Presents := Presents + 1;
      end case;
   end Image_Done;

end Bench_Plot;
