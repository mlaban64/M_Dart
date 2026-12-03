--  Bench_Plot provides the plotting strategies used by the m_dart benchmark.
--
--  The ray tracer plots a rendered pixel into the window twice: once while
--  tracing (the progressive preview) and once while tone mapping (the final
--  image). Each strategy below decides how often the window is presented:
--
--     None      - no window output at all; measures the pure compute cost
--     Pixel     - one present per pixel (what Set_Pixel_With_Buffer does)
--     Row       - one present per row
--     Band_N    - one present per band of N rows
--     Last_Row  - a single present at the very end of the image
--
--  All strategies except None use the *No_Flush library calls, so they only
--  differ in how often GfxLib_FlushWindow is called.

with M_GraphiX; use M_GraphiX;

package Bench_Plot is

   type Strategy_Kind is
     (None,
      Pixel,
      Row,
      Band_2,
      Band_4,
      Band_8,
      Band_16,
      Band_32,
      Last_Row);

   Default_Strategy : constant Strategy_Kind := Band_8;
   --  Production default: the render pass still presents once per row through
   --  GfxLib_CheckEvent_Waiting, while the tone-map pass presents in bands of
   --  8 rows.  Use --strategy to override when benchmarking.

   procedure Set_Strategy (S : in Strategy_Kind);
   --<summary>Selects the plotting strategy used by the next rendering pass</summary>

   function Strategy return Strategy_Kind;
   --<summary>Returns the currently selected plotting strategy</summary>

   function Parse_Strategy (Name : in String; S : out Strategy_Kind) return Boolean;
   --<summary>Converts a command line name into a strategy</summary>
   --<description>Accepts none, pixel, row, band2, band4, band8, band16, band32
   --and last. Returns False when the name is not recognised</description>

   function Strategy_Name (S : in Strategy_Kind) return String;
   --<summary>Returns the command line name of a strategy</summary>

   procedure Reset_Presents;
   --<summary>Clears the present counter; call before each rendering pass</summary>

   function Present_Count return Natural;
   --<summary>Returns the number of GfxLib_FlushWindow calls since the last reset</summary>

   procedure Plot_Radiance (X, Y : in Integer; R, G, B : in Float);
   --<summary>Plots a 0.0 .. 1.0 radiance pixel according to the strategy</summary>

   procedure Plot_Color (X, Y, R, G, B : in Integer);
   --<summary>Plots a 0 .. 255 color pixel according to the strategy</summary>

   procedure Row_Done (Y : in Integer);
   --<summary>Must be called after the last pixel of row Y has been plotted</summary>
   --<description>Presents the window when the strategy's cadence requires it</description>

   procedure Image_Done;
   --<summary>Must be called after the last row of the image has been plotted</summary>

end Bench_Plot;
