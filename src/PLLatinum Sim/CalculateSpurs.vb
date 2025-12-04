' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module CalculateSpurs

    Structure FractionalSpurInfo
        Dim Fnum As Long
        Dim Fden As Long
        Dim Order As Integer
        Dim Dither As Double
        Dim Seed0 As Long
        Dim Seed1 As Long
        Dim Spur() As Double
        Dim FeedbackDivide As Double
        Dim SequenceLength As Long
        Dim SequenceType As Integer
        Dim DisplaySequenceLength As Long
        Dim OutputDivide As Double
        Dim PreNdivide As Long
        Dim Sequence() As Integer

    End Structure
    Sub UpdateSpursTab(ByRef frm As TIPLLatinumForm, SpursSheet As Object)
        Dim Filter As LoopFilter, Offset As Double
        Dim Rolloff As Double, VCO_Gain As Double
        Dim a As Double, b As Double, x As Double, y As Double, z As Double, i As Integer, SubFractionalDivisor As Long, TotalSpur As Double
        Dim Fpd_BPS As Double, Fpd_CPLeakage As Double, Fpd_VCOXtalk As Double

        Dim Fvco As Double, Fosc As Double, Fout As Double
        Dim IBS_InBand_FOM As Double
        Dim ActiveRow As Integer, Spurs As FractionalSpurInfo, SpurShaping As Double, SpurArea As Double, DitheredSpurs As FractionalSpurInfo
        Dim SpurPower As Double, SpurJitter As Double, MinOffset As Double, MaxOffset As Double
        Dim FvcoModFpdInBand As Double, FvcoModFpdOutband As Double
        Dim FvcoModFoscInband As Double, FvcoModFoscOutband As Double, FvcoModFoscOffset As Double, FvcoModFoscSpur As Double, FvcoModFoscFound As Boolean
        Dim FoutModFoscInband As Double, FoutModFoscOutband As Double, FoutModFoscOffset As Double, FoutModFoscSpur As Double, FoutModFoscFound As Boolean
        Dim i_Spur1 As Long, i_Spur2 As Long, i_Spur3 As Long, i_IBS As Long, i_FvcoModFosc As Long, i_FoutModFosc As Long, i_FvcoModFpd As Long



        Dim Spur_Worst As Double

        Dim Spur As Double, SpurType As String
        Dim NumSpurMechanisms As Integer, SpurMechanism(10) As String, SpurMechanismSpur(10) As Double
        Dim Ymin As Double, Ymax As Double, Xmin As Double, Xmax As Double
        Dim ShowLegend_Fpd As Boolean, ShowLegend_IBS As Boolean, ShowLegend_PrimFrac As Boolean, ShowLegend_SubFrac As Boolean
        Dim ShowLegend_PFD_Leakage As Boolean, ShowLegend_PFD_Pulse As Boolean, ShowLegend_PFD_VCOXtalk As Boolean, ShowLegend_MASH_Linear As Boolean, ShowLegend_MASH_Nonlinear As Boolean, ShowLegend_SpurShaping As Boolean
        Dim ShowLegend1_FvcoModFpd As Boolean, ShowLegend1_FvcoModFosc As Boolean, ShowLegend1_FoutModFosc As Double, ShowLegend2_FvcoModFpd As Boolean, ShowLegend2_FvcoModFosc As Boolean, ShowLegend2_FoutModFosc As Double
        Dim QuitTimer As Long, MaxTimeout As Long, bCancel As Boolean

        QuitTimer = TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour
        MaxTimeout = CLng(frm.txtbox_Diagram_MaxCalcTime.Text)
        bCancel = False

        SpurType = "Null"
        ShowLegend_Fpd = False
        ShowLegend_IBS = False
        ShowLegend_PrimFrac = False
        ShowLegend_SubFrac = False

        ShowLegend1_FvcoModFosc = False
        ShowLegend1_FvcoModFpd = False
        ShowLegend1_FoutModFosc = False

        ShowLegend2_FvcoModFosc = False
        ShowLegend2_FvcoModFpd = False
        ShowLegend2_FoutModFosc = False

        ShowLegend_MASH_Linear = False
        ShowLegend_MASH_Nonlinear = False
        ShowLegend_PFD_Leakage = False
        ShowLegend_PFD_Pulse = False
        ShowLegend_PFD_VCOXtalk = False
        ShowLegend_SpurShaping = False

        '   Hide all Spur text boxes and then unhide later if needed
        frm.txtbox_SP_Offset_Fpd.Hide()
        frm.txtbox_SP_Fpd.Hide()
        frm.txtbox_SP_CL_Fpd.Hide()
        frm.txtbox_SP_VCOG_Fpd.Hide()
        frm.txtbox_SP_Fpd_M1.Hide()
        frm.txtbox_SP_Fpd_MS1.Hide()
        frm.txtbox_SP_Fpd_M2.Hide()
        frm.txtbox_SP_Fpd_MS2.Hide()
        frm.txtbox_SP_Fpd_M3.Hide()
        frm.txtbox_SP_Fpd_MS3.Hide()
        frm.lbl_SP_Type_Fpd.Hide()

        frm.txtbox_SP_Offset_Fpd2.Hide()
        frm.txtbox_SP_Fpd2.Hide()
        frm.txtbox_SP_CL_Fpd2.Hide()
        frm.txtbox_SP_VCOG_Fpd2.Hide()
        frm.txtbox_SP_Fpd2_M1.Hide()
        frm.txtbox_SP_Fpd2_MS1.Hide()
        frm.txtbox_SP_Fpd2_M2.Hide()
        frm.txtbox_SP_Fpd2_MS2.Hide()
        frm.txtbox_SP_Fpd2_M3.Hide()
        frm.txtbox_SP_Fpd2_MS3.Hide()
        frm.lbl_SP_Type_Fpd2.Hide()

        frm.txtbox_SP_Offset_Fpd3.Hide()
        frm.txtbox_SP_Fpd3.Hide()
        frm.txtbox_SP_CL_Fpd3.Hide()
        frm.txtbox_SP_VCOG_Fpd3.Hide()
        frm.txtbox_SP_Fpd3_M1.Hide()
        frm.txtbox_SP_Fpd3_MS1.Hide()
        frm.txtbox_SP_Fpd3_M2.Hide()
        frm.txtbox_SP_Fpd3_MS2.Hide()
        frm.txtbox_SP_Fpd3_M3.Hide()
        frm.txtbox_SP_Fpd3_MS3.Hide()
        frm.lbl_SP_Type_Fpd3.Hide()

        frm.txtbox_SP_Offset_IBS.Hide()
        frm.txtbox_SP_IBS.Hide()
        frm.txtbox_SP_CL_IBS.Hide()
        frm.txtbox_SP_VCOG_IBS.Hide()
        frm.txtbox_SP_IBS_M1.Hide()
        frm.txtbox_SP_IBS_MS1.Hide()
        frm.txtbox_SP_IBS_M2.Hide()
        frm.txtbox_SP_IBS_MS2.Hide()
        frm.txtbox_SP_IBS_M3.Hide()
        frm.txtbox_SP_IBS_MS3.Hide()
        frm.lbl_SP_Type_IBS.Hide()

        frm.txtbox_SP_Spur1.Hide()
        frm.txtbox_SP_CL_Spur1.Hide()
        frm.txtbox_SP_VCOG_Spur1.Hide()
        frm.txtbox_SP_Spur1_M1.Hide()
        frm.txtbox_SP_Spur1_MS1.Hide()
        frm.txtbox_SP_Spur1_M2.Hide()
        frm.txtbox_SP_Spur1_MS2.Hide()
        frm.txtbox_SP_Spur1_M3.Hide()
        frm.txtbox_SP_Spur1_MS3.Hide()
        frm.txtbox_SP_Type_Spur1.Hide()

        frm.txtbox_SP_Spur2.Hide()
        frm.txtbox_SP_CL_Spur2.Hide()
        frm.txtbox_SP_VCOG_Spur2.Hide()
        frm.txtbox_SP_Spur2_M1.Hide()
        frm.txtbox_SP_Spur2_MS1.Hide()
        frm.txtbox_SP_Spur2_M2.Hide()
        frm.txtbox_SP_Spur2_MS2.Hide()
        frm.txtbox_SP_Spur2_M3.Hide()
        frm.txtbox_SP_Spur2_MS3.Hide()
        frm.txtbox_SP_Type_Spur2.Hide()

        frm.txtbox_SP_Spur3.Hide()
        frm.txtbox_SP_CL_Spur3.Hide()
        frm.txtbox_SP_VCOG_Spur3.Hide()
        frm.txtbox_SP_Spur3_M1.Hide()
        frm.txtbox_SP_Spur3_MS1.Hide()
        frm.txtbox_SP_Spur3_M2.Hide()
        frm.txtbox_SP_Spur3_MS2.Hide()
        frm.txtbox_SP_Spur3_M3.Hide()
        frm.txtbox_SP_Spur3_MS3.Hide()
        frm.txtbox_SP_Type_Spur3.Hide()

        Spur_Worst = -1000
        frm.txtbox_SP_Worst.Hide()
        frm.txtbox_SP_CL_Worst.Hide()
        frm.txtbox_SP_VCOG_Worst.Hide()
        frm.txtbox_SP_Worst_M1.Hide()
        frm.txtbox_SP_Worst_MS1.Hide()
        frm.txtbox_SP_Worst_M2.Hide()
        frm.txtbox_SP_Worst_MS2.Hide()
        frm.txtbox_SP_Worst_M3.Hide()
        frm.txtbox_SP_Worst_MS3.Hide()
        frm.lbl_SP_Type_Worst.Hide()

        frm.chart_SP_Primary.Series("Phase Detector").Points.Clear()
        frm.chart_SP_Primary.Series("Integer Boundary").Points.Clear()
        frm.chart_SP_Primary.Series("Primary Fractional").Points.Clear()
        frm.chart_SP_Primary.Series("Sub Fractional").Points.Clear()
        frm.chart_SP_Primary.Series("Fvco%Fosc").Points.Clear()
        frm.chart_SP_Primary.Series("Fvco%Fpd").Points.Clear()
        frm.chart_SP_Primary.Series("Fout%Fosc").Points.Clear()

        frm.chart_SP_Decomposition.Series("PFD_Leakage").Points.Clear()
        frm.chart_SP_Decomposition.Series("PFD_Pulse").Points.Clear()
        frm.chart_SP_Decomposition.Series("PFD_VCOXtalk").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_Linear").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_NonLinear").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fvco%Fpd").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_SpurShaping").Points.Clear()

        Filter = GetFilterValues(frm)
        Call CalculateFilterCharacteristics(Filter)
        If Filter.Type = "Undefined" Then Exit Sub

        '   Get Info From Tab
        Fpd_BPS = Convert.ToDouble(frm.txtbox_SP_Fpd_BasePulse.Text)
        Fpd_CPLeakage = Convert.ToDouble(frm.txtbox_SP_Fpd_Leakage.Text)
        Fpd_VCOXtalk = Convert.ToDouble(frm.txtbox_SP_Fpd_OutBand.Text)

        IBS_InBand_FOM = CDbl(frm.txtbox_SP_IBS_InBand.Text)
        FvcoModFpdInBand = CDbl(frm.txtbox_SP_XTALK_FvcoModFpd_InBand.Text)
        FvcoModFpdOutband = Convert.ToDouble(frm.txtbox_SP_XTALK_FvcoModFpd_OutBand.Text)

        FvcoModFoscInband = CDbl(frm.txtbox_SP_XTALK_FvcoModFosc_InBand.Text)
        FvcoModFoscOutband = CDbl(frm.txtbox_SP_XTALK_FvcoModFosc_OutBand.Text)

        FoutModFoscInband = CDbl(frm.txtbox_SP_XTALK_FoutModFosc_InBand.Text)
        FoutModFoscOutband = CDbl(frm.txtbox_SP_XTALK_FoutModFosc_Outband.Text)

        Fosc = Convert.ToDouble(frm.txtbox_Diagram_Fosc.Text) * 1000000.0#
        Fvco = Convert.ToDouble(frm.txtbox_Diagram_Fvco.Text) * 1000000.0#
        Fout = Convert.ToDouble(frm.txtbox_Diagram_Fout.Text) * 1000000.0#

        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") Then
            Spurs.OutputDivide = 1.0 / Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        Else
            Spurs.OutputDivide = Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        End If

        If frm.cmb_Diagram_PreN.Text = "" Then
            Spurs.PreNdivide = 1
        Else
            Spurs.PreNdivide = CInt(frm.cmb_Diagram_PreN.Text)
        End If

        If Spurs.PreNdivide < 1 Then Spurs.PreNdivide = 1

        If frm.chkbox_SP_InjectMASHClockDistortion.Checked Then
            Spurs.FeedbackDivide = Filter.N
        Else
            Spurs.FeedbackDivide = 0
        End If

        '   Get Order and Dither
        Spurs.Order = Convert.ToInt16(frm.cmb_Diagram_FractionalOrder.Text)
        Spurs.Dither = Convert.ToDouble(frm.txtbox_Diagram_Randomization.Text) / 100

        If (Spurs.Dither < 0) Then
            Spurs.Dither = 0
        ElseIf Spurs.Dither > 1 Then
            Spurs.Dither = 1
        End If

        '   Simplify Fnum and Fden
        Spurs.Fnum = Convert.ToInt64(frm.txtbox_Diagram_Fnum.Text)
        Spurs.Fden = Convert.ToInt64(frm.txtbox_Diagram_Fden.Text)

        '   Get Seeds
        Spurs.Seed0 = Convert.ToInt64(frm.txtbox_SP_Seed0.Text)
        Spurs.Seed1 = Convert.ToInt64(frm.txtbox_SP_Seed1.Text)

        If frm.chkbox_SP_ShowMASHShaping.Checked Then
            ShowLegend_SpurShaping = True
        Else
            ShowLegend_SpurShaping = False
        End If

        Call FixPLLFraction(Spurs.Order, Spurs.Dither, Spurs.Fnum, Spurs.Fden, Spurs.Seed0, Spurs.Seed1)

        '   Calculate the Sub-fractional Divisor
        SubFractionalDivisor = 1
        If Spurs.Order > 1 And Spurs.Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        If Spurs.Order > 2 And Spurs.Fden Mod 3 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 3
        End If

        If Spurs.Order > 3 And Spurs.Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        '   Calculate Fractional Sequence Length
        Spurs.SequenceLength = SubFractionalDivisor * Spurs.Fden
        If Spurs.Seed0 + Spurs.Seed1 = 0 Then
            ReDim Spurs.Sequence(Spurs.SequenceLength)
            ReDim DitheredSpurs.Sequence(Spurs.SequenceLength)
        Else
            ReDim Spurs.Sequence(Spurs.SequenceLength + 10)
            ReDim DitheredSpurs.Sequence(Spurs.SequenceLength)
        End If


        '   Find Index of Integer Boundary Spur
        If 2 * Spurs.Fnum < Spurs.Fden Then
            i_IBS = CLng(Spurs.Fnum * Spurs.SequenceLength * 1.0 / Spurs.Fden)
        Else
            i_IBS = CLng((Spurs.Fden - Spurs.Fnum) * Spurs.SequenceLength * 1.0 / Spurs.Fden)
        End If

        '   Find Index of Fvco%Fpd Spur
        i_FvcoModFpd = i_IBS * Spurs.PreNdivide
        i_FvcoModFpd = i_FvcoModFpd Mod Spurs.SequenceLength

        If i_FvcoModFpd * 2 > Spurs.SequenceLength Then
            i_FvcoModFpd = Spurs.SequenceLength - i_FvcoModFpd
        End If

        '   Find Index of Fvco%Fosc Spur
        FvcoModFoscOffset = Math.Abs(Fosc * Math.Round(Fvco / Fosc) - Fvco)
        If FvcoModFoscOffset > Fosc / 2 Then
            FvcoModFoscOffset = Fosc - FvcoModFoscOffset
        End If

        If FvcoModFoscOffset < 0.5 Then
            FvcoModFoscOffset = 0
            FvcoModFoscSpur = -1000
            i_FvcoModFosc = -1
        Else
            i_FvcoModFosc = CLng(Spurs.SequenceLength * FvcoModFoscOffset / Filter.Fpd)

            If Math.Abs(i_FvcoModFosc * 1.0 - Spurs.SequenceLength * FvcoModFoscOffset / Filter.Fpd) > 0.1 Then
                '   If spur offset is not included in the sequence, then set index to -1;  will calculate later
                i_FvcoModFosc = -1
            End If

            VCO_Gain = 20 * Math.Log10(VCOGain(FvcoModFoscOffset * 2 * Math.PI, Filter))
            Rolloff = 2 * Convert2dB(ClosedLoopGain(FvcoModFoscOffset * 2 * Math.PI, Filter) / Filter.N)
            a = FvcoModFoscInband + Rolloff - 20 * Math.Log10(Filter.D)
            b = FvcoModFoscOutband + VCO_Gain - 20 * Math.Log10(Filter.D) - 20 * Math.Log10(FvcoModFoscOffset / 1000000.0)
            FvcoModFoscSpur = Convert2dB(10 ^ (a / 10) + 10 ^ (b / 10))
        End If

        '   Find Index and Amplitude of Fout%Fosc Spur
        FoutModFoscOffset = Math.Abs(Fosc * Math.Round(Fout / Fosc) - Fout)
        If FoutModFoscOffset > Fosc / 2 Then
            FoutModFoscOffset = Fosc - FoutModFoscOffset
        End If

        If FoutModFoscOffset < 0.5 Then
            FoutModFoscOffset = 0
            FoutModFoscSpur = -1000
            i_FoutModFosc = -1
        Else
            i_FoutModFosc = CLng(Spurs.SequenceLength * FoutModFoscOffset / Filter.Fpd)

            If Math.Abs(i_FoutModFosc * 1.0 - Spurs.SequenceLength * FoutModFoscOffset / Filter.Fpd) > 0.1 Then
                '   If spur offset is not included in the sequence, then set index to -1;  will calculate later
                i_FoutModFosc = -1
            End If

            Rolloff = 2 * Convert2dB(ClosedLoopGain(FoutModFoscOffset * 2 * Math.PI, Filter) / Filter.N)
            a = FoutModFoscInband + Rolloff - 20 * Math.Log10(Filter.D)
            b = FoutModFoscOutband + VCO_Gain - 20 * Math.Log10(Filter.D) - 20 * Math.Log10(FoutModFoscOffset / 1000000.0)
            FoutModFoscSpur = Convert2dB(10 ^ (a / 10) + 10 ^ (b / 10))
        End If

        '   Calculate Display Range
        Xmin = CDbl(frm.txtbox_SP_Xmin.Text)
        Xmax = CDbl(frm.txtbox_SP_Xmax.Text)

        frm.chart_SP_Primary.ChartAreas(0).AxisX.Minimum = Xmin
        frm.chart_SP_Decomposition.ChartAreas(0).AxisX.Minimum = Xmin
        frm.chart_SP_Primary.ChartAreas(0).AxisX.Maximum = Xmax
        frm.chart_SP_Decomposition.ChartAreas(0).AxisX.Maximum = Xmax

        Spurs.DisplaySequenceLength = Math.Ceiling(Spurs.SequenceLength * Xmax * 1000.0 * Spurs.PreNdivide / Filter.Fpd)
        ReDim Spurs.Spur(Spurs.DisplaySequenceLength)
        ReDim DitheredSpurs.Spur(Spurs.DisplaySequenceLength)

        DitheredSpurs.DisplaySequenceLength = Spurs.DisplaySequenceLength
        DitheredSpurs.Dither = 1
        DitheredSpurs.Fden = Spurs.Fden
        DitheredSpurs.FeedbackDivide = Spurs.FeedbackDivide
        DitheredSpurs.Fnum = Spurs.Fnum
        DitheredSpurs.Order = Spurs.Order
        DitheredSpurs.OutputDivide = Spurs.OutputDivide
        DitheredSpurs.PreNdivide = Spurs.PreNdivide
        DitheredSpurs.Seed0 = 0
        DitheredSpurs.Seed1 = 1
        DitheredSpurs.SequenceLength = Spurs.SequenceLength
        DitheredSpurs.SequenceType = 0

        '   Get User Offsets
        i_Spur1 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset1.Text) / Filter.Fpd)
        i_Spur2 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset2.Text) / Filter.Fpd)
        i_Spur3 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset3.Text) / Filter.Fpd)


        MinOffset = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Lower.Text) * 1000
        MaxOffset = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Upper.Text) * 1000000.0


        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            SpursSheet.Range("A1:X1").ColumnWidth = 16
            SpursSheet.Range("A5:X5").Font.Bold = True

            SpursSheet.Range("A5").Value = "Offset (kHz)"
            SpursSheet.Range("B5").Value = "Type"
            SpursSheet.Range("C5").Value = "Total Spur (dBc)"

            SpursSheet.Range("E5").Value = "Rolloff"
            SpursSheet.Range("F5").Value = "VCOGain"

            SpursSheet.Range("H5").Value = "M1"
            SpursSheet.Range("I5").Value = "S1"

            SpursSheet.Range("J5").Value = "M2"
            SpursSheet.Range("K5").Value = "S2"

            SpursSheet.Range("L5").Value = "M3"
            SpursSheet.Range("M5").Value = "S3"

            SpursSheet.Range("N5").Value = "M4"
            SpursSheet.Range("O5").Value = "S4"

            SpursSheet.Range("P5").Value = "M5"
            SpursSheet.Range("Q5").Value = "S5"

            ActiveRow = 6
        End If

        '   Do First Phase Detector Spur
        Offset = Filter.Fpd
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(1.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(1.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd.Show()
        frm.txtbox_SP_CL_Fpd.Show()
        frm.txtbox_SP_Fpd.Show()
        frm.txtbox_SP_VCOG_Fpd.Show()
        frm.lbl_SP_Type_Fpd.Show()

        frm.txtbox_SP_Offset_Fpd.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd.Text = Math.Round(VCO_Gain, 1)



        If x > -500 Then
            frm.txtbox_SP_Fpd_M1.Show()
            frm.txtbox_SP_Fpd_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd_MS1.Show()
            frm.txtbox_SP_Fpd_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd_M2.Show()
            frm.txtbox_SP_Fpd_MS2.Show()
            frm.txtbox_SP_Fpd_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd_M3.Show()
            frm.txtbox_SP_Fpd_MS3.Show()
            frm.txtbox_SP_Fpd_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd_MS3.Text = z.ToString("####.#")
        End If

        '   Do Second Fpd Spur
        Offset = Filter.Fpd * 2
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(2.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(2.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd2.Show()
        frm.txtbox_SP_CL_Fpd2.Show()
        frm.txtbox_SP_Fpd2.Show()
        frm.txtbox_SP_VCOG_Fpd2.Show()
        frm.lbl_SP_Type_Fpd2.Show()

        frm.txtbox_SP_Offset_Fpd2.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd2.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd2.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd2.Text = Math.Round(VCO_Gain, 1)


        If x > -500 Then
            frm.txtbox_SP_Fpd2_M1.Show()
            frm.txtbox_SP_Fpd2_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd2_MS1.Show()
            frm.txtbox_SP_Fpd2_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd2_M2.Show()
            frm.txtbox_SP_Fpd2_MS2.Show()
            frm.txtbox_SP_Fpd2_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd2_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd2_M3.Show()
            frm.txtbox_SP_Fpd2_MS3.Show()
            frm.txtbox_SP_Fpd2_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd2_MS3.Text = z.ToString("####.#")
        End If

        '   Do Third Fpd Spur
        Offset = Filter.Fpd * 3
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(3.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(3.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd3.Show()
        frm.txtbox_SP_CL_Fpd3.Show()
        frm.txtbox_SP_Fpd3.Show()
        frm.txtbox_SP_VCOG_Fpd3.Show()
        frm.lbl_SP_Type_Fpd3.Show()

        frm.txtbox_SP_Offset_Fpd3.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd3.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd3.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd3.Text = Math.Round(VCO_Gain, 1)

        If x > -500 Then
            frm.txtbox_SP_Fpd3_M1.Show()
            frm.txtbox_SP_Fpd3_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd3_MS1.Show()
            frm.txtbox_SP_Fpd3_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd3_M2.Show()
            frm.txtbox_SP_Fpd3_MS2.Show()
            frm.txtbox_SP_Fpd3_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd3_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd3_M3.Show()
            frm.txtbox_SP_Fpd3_MS3.Show()
            frm.txtbox_SP_Fpd3_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd3_MS3.Text = z.ToString("####.#")
        End If

        '   Fractional Spurs
        '   *Note that to improve speed of calculations, spurs calculations are done first in regular, not logarithmic units

        If (Spurs.Fden > 1) And (Spurs.Order > 0) Then
            '   Do Dithered Spurs

            Call GenerateFractionalSpurs(frm, Spurs, bCancel, QuitTimer, MaxTimeout)

            If Spurs.Dither > 0.01 Then
                Call GenerateDitheredFractionalSpurs(frm, DitheredSpurs, bCancel, QuitTimer, MaxTimeout)
            Else
                DitheredSpurs = Spurs
            End If
        End If

        If bCancel Then
            Spurs.Fden = 1
            Spurs.DisplaySequenceLength = 1
        End If

        Ymin = 1000000000000.0
        Ymax = -1000
        SpurArea = 0
        FoutModFoscFound = False
        FvcoModFoscFound = False

        For i = 1 To Spurs.DisplaySequenceLength

            Offset = Filter.Fpd / Spurs.SequenceLength * i
            Rolloff = (ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N) ^ 2
            VCO_Gain = (VCOGain(Offset * 2 * Math.PI, Filter)) ^ 2
            NumSpurMechanisms = 0

            '   Do SpurShaping
            If (Spurs.Order > 0) And (Spurs.Fden > 1) Then
                If (1 = Spurs.SequenceType) Then
                    SpurShaping = (2 * Math.PI) ^ 2 * (2 * Math.Sin(Math.PI * Offset / Filter.Fpd)) ^ (2 * (2 - 1)) / 12
                Else
                    SpurShaping = (2 * Math.PI) ^ 2 * (2 * Math.Sin(Math.PI * Offset / Filter.Fpd)) ^ (2 * (Spurs.Order - 1)) / 12
                End If
                SpurShaping = SpurShaping

                If frm.chkbox_SP_ShowMASHShaping.Checked Then
                    frm.chart_SP_Decomposition.Series("MASH_SpurShaping").Points.AddXY(Offset / 1000, Convert2dB(SpurShaping * Rolloff * (Spurs.PreNdivide * 1.0 / Filter.D) ^ 2))
                End If
            End If

            '   Fvco%Fosc Spur
            If (i = i_FvcoModFosc) Then
                FvcoModFoscFound = True
                If FvcoModFoscSpur > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fvco%Fosc"
                    SpurMechanismSpur(NumSpurMechanisms) = FvcoModFoscSpur
                End If
            End If

            '   Fout%Fosc Spur
            If (i = i_FoutModFosc) Then
                FoutModFoscFound = True
                If FoutModFoscSpur > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fout%Fosc"
                    SpurMechanismSpur(NumSpurMechanisms) = FoutModFoscSpur
                End If
            End If


            If (i Mod Spurs.SequenceLength) = 0 Then
                '   Fpd Spurs
                x = 10 ^ (16.0 / 10) * (Fpd_CPLeakage * 0.000000001 / Filter.Kpd) * Rolloff * (Filter.N * 1.0 / Filter.D) ^ 2
                y = 10 ^ (Fpd_BPS / 10) * (Spurs.SequenceLength * 1.0 / i) ^ 2 * Rolloff * (Filter.N * 1.0 / Filter.D) ^ 2 * (Filter.Fpd) ^ 4
                z = 10 ^ (Fpd_VCOXtalk / 10) * VCO_Gain * (Spurs.SequenceLength * 1.0 / i) ^ 2 / Filter.D ^ 2

                Spur = 0.5 * 10 * Math.Log10(x ^ 2 + y ^ 2 + z ^ 2)
                If Spur > -500 Then
                    If x > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_Leakage"
                        SpurMechanismSpur(NumSpurMechanisms) = x
                    End If
                    If y > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_Pulse"
                        SpurMechanismSpur(NumSpurMechanisms) = y
                    End If
                    If z > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_VCOXtalk"
                        SpurMechanismSpur(NumSpurMechanisms) = z
                    End If

                End If

            ElseIf (Spurs.Order > 0) And (Spurs.Fden > 1) Then
                '   x  =   MASH Spur, sum of:   a=MASH-Linear, b=MASH_NonLinear, y = Fvco%Fpd

                '   MASH_Linear Spurs


                '   Modify MASH_Linear Spur with Dithering
                If (Spurs.Dither > 0.01) Then
                    '   Define b to be a dither amplification.  So dither 0 and 1 map to 0 and 1, but want other values to map closer to 1 to exaggerate impact of dithering
                    a = Spurs.Spur(i) * Rolloff * (Spurs.PreNdivide * 1.0 / Filter.D) ^ 2
                    x = (1.0 - Spurs.Dither) ^ 4

                    If (0 = i Mod SubFractionalDivisor) Then
                        '  MASH-Linear Primary Fractional Spurs are averaged with SpurShaping. 
                        b = DitheredSpurs.Spur(i / SubFractionalDivisor) * Rolloff * (Spurs.PreNdivide * 1.0 / Filter.D) ^ 2
                    Else
                        '   MASH_Linear sub-fractional spurs are averaged down to 0
                        b = 0
                    End If

                    a = Convert2dB(x * a + (1 - x) * b)
                Else
                    a = Spurs.Spur(i) * Rolloff * (Spurs.PreNdivide * 1.0 / Filter.D) ^ 2
                    a = Convert2dB(a)
                End If

                '   IBS and FvcoModFpd_InBand
                b = -1000
                If (i = i_IBS) Then
                    b = IBS_InBand_FOM + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)
                End If

                '       y   =   Fvco%Fpd Spur
                If (i = i_FvcoModFpd) Then
                    y = FvcoModFpdOutband + VCO_Gain - 20 * Math.Log10(Offset / 1000000) - 20 * Math.Log10(Filter.D)

                    '   Also add component to IBS spur
                    If (i = i_IBS) And (FvcoModFpdInBand > -500) Then
                        x = FvcoModFpdInBand + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)
                        If (x > b) Then
                            b = x
                        End If
                        x = -1000
                    End If
                Else
                    y = -1000
                End If


                If a > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "MASH_Linear"
                    SpurMechanismSpur(NumSpurMechanisms) = a
                End If

                If b > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "MASH_NonLinear"
                    SpurMechanismSpur(NumSpurMechanisms) = b
                End If

                If y > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fvco%Fpd"
                    SpurMechanismSpur(NumSpurMechanisms) = y
                End If
            End If

            '   Calculate the total Spur
            TotalSpur = 0
            For j = 1 To NumSpurMechanisms
                If SpurMechanismSpur(j) > -500 Then
                    TotalSpur = TotalSpur + 10 ^ (SpurMechanismSpur(j) / 10)
                End If
            Next

            If (Offset > MinOffset - 1) And (Offset < MaxOffset + 1) Then
                SpurArea = SpurArea + TotalSpur
            End If

            TotalSpur = Convert2dB(TotalSpur)

            If TotalSpur > -500 Then

                '   Add to Phase Noise Graph if requested
                If frm.chkbox_PN_Spurs_Include.Checked Then
                    frm.chart_PN_Primary.Series("Spurs").Points.AddXY(Offset, TotalSpur)
                End If

                '   Get Min/Max Info for Chart
                If TotalSpur > Ymax Then Ymax = TotalSpur
                If TotalSpur < Ymin Then Ymin = TotalSpur

                '   Determine Spur Type and Add to Chart
                If (i Mod Spurs.SequenceLength) = 0 Then
                    If i = Spurs.SequenceLength Then
                        SpurType = "Fpd"
                    Else
                        SpurType = "Fpd (x" + CStr(i_Spur2 / Spurs.SequenceLength) + ")"
                    End If
                    frm.chart_SP_Primary.Series("Phase Detector").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_Fpd = True
                ElseIf i = i_IBS Then
                    SpurType = "IBS"
                    frm.chart_SP_Primary.Series("Integer Boundary").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_IBS = True
                ElseIf i = i_FvcoModFpd Then
                    SpurType = "Fvco%Fpd"
                    frm.chart_SP_Primary.Series("Fvco%Fpd").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FvcoModFpd = True
                ElseIf i = i_FvcoModFosc Then
                    SpurType = "Fvco%Fosc"
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FvcoModFosc = True
                    '             ElseIf Math.Abs(Offset - FoutModFoscOffset / 1000) < 0.00001 Then
                ElseIf i = i_FoutModFosc Then
                    SpurType = "Fout%Fosc"
                    frm.chart_SP_Primary.Series("Fout%Fosc").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FoutModFosc = True
                ElseIf (i Mod SubFractionalDivisor) = 0 Then
                    SpurType = "Prim Frac"
                    frm.chart_SP_Primary.Series("Primary Fractional").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_PrimFrac = True
                Else
                    SpurType = "Sub Frac"
                    frm.chart_SP_Primary.Series("Sub Fractional").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_SubFrac = True
                End If

                '   Add Spur by Mechanism to SpursGraph2
                For j = 1 To NumSpurMechanisms
                    If SpurMechanism(j) = "PFD_Leakage" Then
                        frm.chart_SP_Decomposition.Series("PFD_Leakage").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_Leakage = True

                    ElseIf SpurMechanism(j) = "PFD_Pulse" Then
                        frm.chart_SP_Decomposition.Series("PFD_Pulse").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_Pulse = True

                    ElseIf SpurMechanism(j) = "PFD_VCOXtalk" Then
                        frm.chart_SP_Decomposition.Series("PFD_VCOXtalk").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_VCOXtalk = True

                    ElseIf SpurMechanism(j) = "MASH_Linear" Then
                        frm.chart_SP_Decomposition.Series("MASH_Linear").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_MASH_Linear = True

                    ElseIf SpurMechanism(j) = "MASH_NonLinear" Then
                        frm.chart_SP_Decomposition.Series("MASH_NonLinear").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_MASH_Nonlinear = True

                    ElseIf SpurMechanism(j) = "Fvco%Fpd" Then
                        frm.chart_SP_Decomposition.Series("Fvco%Fpd").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend2_FvcoModFpd = True

                    ElseIf SpurMechanism(j) = "Fvco%Fosc" Then
                        frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))

                    ElseIf SpurMechanism(j) = "Fout%Fosc" Then
                        frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))

                    End If
                Next

                If i = i_IBS Then
                    frm.txtbox_SP_Offset_IBS.Show()
                    frm.txtbox_SP_CL_IBS.Show()
                    frm.txtbox_SP_IBS.Show()
                    frm.txtbox_SP_VCOG_IBS.Show()
                    frm.lbl_SP_Type_IBS.Show()

                    frm.txtbox_SP_Offset_IBS.Text = (Offset / 1000).ToString("####.#")
                    frm.txtbox_SP_IBS.Text = (TotalSpur).ToString("####.#")
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_IBS.Text = "0"
                    Else
                        frm.txtbox_SP_CL_IBS.Text = Rolloff.ToString("####.#")
                    End If

                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_IBS.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_IBS.Text = VCO_Gain.ToString("####.#")
                    End If


                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_IBS_M1.Show()
                        frm.txtbox_SP_IBS_MS1.Show()
                        frm.txtbox_SP_IBS_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_IBS_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_IBS_M2.Show()
                        frm.txtbox_SP_IBS_MS2.Show()
                        frm.txtbox_SP_IBS_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_IBS_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_IBS_M3.Show()
                        frm.txtbox_SP_IBS_MS3.Show()
                        frm.txtbox_SP_IBS_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_IBS_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_IBS_M3.Show()
                        frm.txtbox_SP_IBS_MS3.Show()
                        frm.txtbox_SP_IBS_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_IBS_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If

                End If

                If i = i_Spur1 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur1.Show()
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Show()

                    frm.txtbox_SP_Spur1.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset1.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur1

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur1_M1.Show()
                        frm.txtbox_SP_Spur1_MS1.Show()
                        frm.txtbox_SP_Spur1_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur1_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur1_M2.Show()
                        frm.txtbox_SP_Spur1_MS2.Show()
                        frm.txtbox_SP_Spur1_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur1_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur1_M3.Show()
                        frm.txtbox_SP_Spur1_MS3.Show()
                        frm.txtbox_SP_Spur1_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur1_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur1_M3.Show()
                        frm.txtbox_SP_Spur1_MS3.Show()
                        frm.txtbox_SP_Spur1_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur1_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If

                End If

                If i = i_Spur2 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur2.Show()
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Show()

                    frm.txtbox_SP_Spur2.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset2.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur2

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur2_M1.Show()
                        frm.txtbox_SP_Spur2_MS1.Show()
                        frm.txtbox_SP_Spur2_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur2_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur2_M2.Show()
                        frm.txtbox_SP_Spur2_MS2.Show()
                        frm.txtbox_SP_Spur2_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur2_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur2_M2.Show()
                        frm.txtbox_SP_Spur2_MS2.Show()
                        frm.txtbox_SP_Spur2_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur2_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur2_M3.Show()
                        frm.txtbox_SP_Spur2_MS3.Show()
                        frm.txtbox_SP_Spur2_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur2_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If
                End If

                If i = i_Spur3 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur3.Show()
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Show()

                    frm.txtbox_SP_Spur3.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset3.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur3

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur3_M1.Show()
                        frm.txtbox_SP_Spur3_MS1.Show()
                        frm.txtbox_SP_Spur3_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur3_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur3_M2.Show()
                        frm.txtbox_SP_Spur3_MS2.Show()
                        frm.txtbox_SP_Spur3_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur3_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur3_M3.Show()
                        frm.txtbox_SP_Spur3_MS3.Show()
                        frm.txtbox_SP_Spur3_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur3_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur3_M3.Show()
                        frm.txtbox_SP_Spur3_MS3.Show()
                        frm.txtbox_SP_Spur3_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur3_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If
                End If


                If frm.MenuItem_Data_ExportDataToExcel.Checked Then

                    SpursSheet.cells(ActiveRow, 1) = Offset / 1000
                    SpursSheet.cells(ActiveRow, 2) = SpurType
                    SpursSheet.cells(ActiveRow, 3) = (TotalSpur).ToString("####.#")

                    SpursSheet.cells(ActiveRow, 5) = Rolloff
                    SpursSheet.cells(ActiveRow, 6) = VCO_Gain

                    For j = 1 To NumSpurMechanisms
                        SpursSheet.cells(ActiveRow, 6 + 2 * j) = SpurMechanism(j)
                        SpursSheet.cells(ActiveRow, 6 + 2 * j + 1) = SpurMechanismSpur(j).ToString("####.#")
                    Next


                    ActiveRow = ActiveRow + 1
                End If
            End If

            If (TotalSpur > Spur_Worst) And (TotalSpur > -500) And (i <> i_Spur1) And (i <> i_Spur2) And (i <> i_Spur3) And (i <> i_IBS) And (Spurs.SequenceLength > 1) Then
                Spur_Worst = TotalSpur

                frm.txtbox_SP_Worst.Show()
                frm.txtbox_SP_CL_Worst.Show()
                frm.txtbox_SP_VCOG_Worst.Show()
                frm.lbl_SP_Type_Worst.Show()


                frm.txtbox_SP_Worst.Text = (TotalSpur).ToString("####.#")
                frm.txtbox_SP_Offset_Worst.Text = (Offset / 1000).ToString("####.#")
                frm.lbl_SP_Type_Worst.Text = SpurType
                If Math.Abs(Rolloff) < 0.05 Then
                    frm.txtbox_SP_CL_Worst.Text = "0"
                Else
                    frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                End If
                If Math.Abs(VCO_Gain) < 0.05 Then
                    frm.txtbox_SP_VCOG_Worst.Text = "0"
                Else
                    frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                End If


                If NumSpurMechanisms > 0 Then
                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_MS1.Show()
                    frm.txtbox_SP_Worst_M1.Text = SpurMechanism(1)
                    frm.txtbox_SP_Worst_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                End If
                If NumSpurMechanisms > 1 Then
                    frm.txtbox_SP_Worst_M2.Show()
                    frm.txtbox_SP_Worst_MS2.Show()
                    frm.txtbox_SP_Worst_M2.Text = SpurMechanism(2)
                    frm.txtbox_SP_Worst_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                End If
                If NumSpurMechanisms = 3 Then
                    frm.txtbox_SP_Worst_M3.Show()
                    frm.txtbox_SP_Worst_MS3.Show()
                    frm.txtbox_SP_Worst_M3.Text = SpurMechanism(3)
                    frm.txtbox_SP_Worst_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                End If
                If NumSpurMechanisms > 3 Then
                    frm.txtbox_SP_Worst_M3.Show()
                    frm.txtbox_SP_Worst_MS3.Show()
                    frm.txtbox_SP_Worst_M3.Text = "Others"
                    x = 0
                    For j = 3 To NumSpurMechanisms
                        x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                    Next
                    frm.txtbox_SP_Worst_MS3.Text = Convert2dB(x).ToString("####.#")
                End If
            End If

            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If


        Next i

        '   Now do one last check to ensure that Fvco%Fosc and Fout%Fout Spurs are found
        If FvcoModFoscFound = False Then
            If FvcoModFoscSpur > -500 Then
                frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)

                If (FvcoModFoscOffset > MinOffset - 1) And (FvcoModFoscOffset < MaxOffset + 1) Then
                    SpurArea = SpurArea + 10 ^ (FvcoModFoscSpur / 10)
                End If

                VCO_Gain = 20 * Math.Log10(VCOGain(FvcoModFoscOffset * 2 * Math.PI, Filter))
                Rolloff = 2 * Convert2dB(ClosedLoopGain(FvcoModFoscOffset * 2 * Math.PI, Filter) / Filter.N)

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset1.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_Spur1.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur1.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur1_M1.Show()
                    frm.txtbox_SP_Spur1_MS1.Show()
                    frm.txtbox_SP_Spur1_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur1_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset2.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_Spur2.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur2.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur2_M1.Show()
                    frm.txtbox_SP_Spur2_MS1.Show()
                    frm.txtbox_SP_Spur2_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur2_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset3.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_Spur3.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur3.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur3_M1.Show()
                    frm.txtbox_SP_Spur3_MS1.Show()
                    frm.txtbox_SP_Spur3_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur3_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If (FvcoModFoscSpur > Spur_Worst) And Not (FvcoModFoscFound) Then
                    FvcoModFoscFound = True
                    Spur_Worst = FvcoModFoscSpur

                    frm.lbl_SP_Type_Worst.Show()
                    frm.lbl_SP_Type_Worst.Text = "Fvco%Fosc"

                    frm.txtbox_SP_Offset_Worst.Text = (FvcoModFoscOffset / 1000).ToString("####.#")

                    frm.txtbox_SP_Worst.Show()
                    frm.txtbox_SP_Worst.Text = (FvcoModFoscSpur).ToString("####.#")

                    frm.txtbox_SP_CL_Worst.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                    End If

                    frm.txtbox_SP_VCOG_Worst.Show()
                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                    End If

                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_MS1.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Worst_MS1.Text = FvcoModFoscSpur.ToString("####.#")

                    frm.txtbox_SP_Worst_M2.Hide()
                    frm.txtbox_SP_Worst_MS2.Hide()
                    frm.txtbox_SP_Worst_M3.Hide()
                    frm.txtbox_SP_Worst_MS3.Hide()

                End If
            End If

            If Math.Abs(FoutModFoscOffset - FvcoModFoscOffset) < 0.0001 Then
                Spur = Convert2dB(10 ^ (FoutModFoscSpur / 10) + 10 ^ (FvcoModFoscSpur / 10))
                If Spur > -500 Then
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, Spur)
                    frm.txtbox_SP_Worst_M2.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Worst_MS2.Show()
                    frm.txtbox_SP_Worst_MS2.Text = FoutModFoscSpur.ToString("####.#")
                    FoutModFoscFound = True
                End If
            Else
                If FvcoModFoscSpur > -500 Then
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)
                End If
            End If
            ShowLegend1_FvcoModFosc = True
        End If

        If FoutModFoscFound = False Then
            If FoutModFoscSpur > -500 Then
                frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.AddXY(FoutModFoscOffset / 1000, FoutModFoscSpur)
                ShowLegend1_FoutModFosc = True
                ShowLegend2_FoutModFosc = True

                If (FoutModFoscOffset > MinOffset - 1) And (FoutModFoscOffset < MaxOffset + 1) Then
                    SpurArea = SpurArea + 10 ^ (FoutModFoscSpur / 10)
                End If

                If Math.Abs(FoutModFoscOffset - FvcoModFoscOffset) < 0.0001 Then
                    Spur = Convert2dB(10 ^ (FvcoModFoscSpur / 10) + 10 ^ (FoutModFoscSpur / 10))
                Else
                    Spur = FoutModFoscSpur
                End If

                VCO_Gain = 20 * Math.Log10(VCOGain(FoutModFoscOffset * 2 * Math.PI, Filter))
                Rolloff = 2 * Convert2dB(ClosedLoopGain(FoutModFoscOffset * 2 * Math.PI, Filter) / Filter.N)

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset1.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_Spur1.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur1.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur1_M1.Show()
                    frm.txtbox_SP_Spur1_MS1.Show()
                    frm.txtbox_SP_Spur1_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur1_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset2.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_Spur2.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur2.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur2_M1.Show()
                    frm.txtbox_SP_Spur2_MS1.Show()
                    frm.txtbox_SP_Spur2_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur2_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset3.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_Spur3.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur3.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur3_M1.Show()
                    frm.txtbox_SP_Spur3_MS1.Show()
                    frm.txtbox_SP_Spur3_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur3_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If (FoutModFoscSpur > Spur_Worst) And Not (FoutModFoscFound) Then
                    Spur_Worst = FoutModFoscSpur

                    frm.lbl_SP_Type_Worst.Show()
                    frm.lbl_SP_Type_Worst.Text = "Fout%Fosc"

                    frm.txtbox_SP_Worst.Show()
                    frm.txtbox_SP_Worst.Text = (FoutModFoscSpur).ToString("####.#")

                    frm.txtbox_SP_CL_Worst.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                    End If

                    frm.txtbox_SP_VCOG_Worst.Show()
                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                    End If

                    frm.txtbox_SP_Offset_Worst.Text = (FoutModFoscOffset / 1000).ToString("####.#")

                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fout%Fosc"

                    frm.txtbox_SP_Worst_MS1.Show()

                    frm.txtbox_SP_Worst_MS2.Text = FoutModFoscSpur.ToString("####.#")
                    ShowLegend1_FoutModFosc = True
                End If
                frm.chart_SP_Primary.Series("Fout%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)

            End If
        End If




        SpurArea = 2 * SpurArea
        SpurJitter = 1.0E+15 * Math.Sqrt(SpurArea) / (2 * Math.PI * Filter.Fpd * Filter.N)
        If SpurArea < 1.0E-17 Then
            SpurPower = -1000
        Else
            SpurPower = 10 * Math.Log10(SpurArea)
        End If
        frm.txtbox_SP_SpurArea.Text = SpurArea.ToString("0.###e0")
        frm.txtbox_SP_SpurPower.Text = SpurPower.ToString("0.###")
        frm.txtbox_SP_SpurJitter.Text = SpurJitter.ToString("0.###")

        '   Set up Graph Y axis
        If frm.chkbox_SP_Autoscale.Checked Then
            Ymin = 10 * Math.Floor(Ymin / 10)
            Ymax = 10 * Math.Ceiling(Ymax / 10)
            If Ymin < -100 Then Ymin = -200
            If Ymax < Ymin + 40 Then
                Ymin = Ymin - 20
                Ymax = Ymin + 40
            End If
            frm.txtbox_SP_Ymin.Text = Ymin
            frm.txtbox_SP_Ymax.Text = Ymax
        Else
            Ymin = CDbl(frm.txtbox_SP_Ymin.Text)
            Ymax = CDbl(frm.txtbox_SP_Ymax.Text)
        End If

        frm.chart_SP_Primary.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_SP_Decomposition.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_SP_Primary.ChartAreas(0).AxisY.Maximum = Ymax
        frm.chart_SP_Decomposition.ChartAreas(0).AxisY.Maximum = Ymax

        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            SpursSheet.range("A1:A3").font.bold = True
            SpursSheet.Cells(1, 1) = "Spur Area"
            SpursSheet.Cells(2, 1) = "Spur Power"
            SpursSheet.Cells(3, 1) = "Spur Jitter"

            SpursSheet.range("C1:C3").font.bold = True
            SpursSheet.Cells(1, 3) = "n/a"
            SpursSheet.Cells(2, 3) = "dBc"
            SpursSheet.Cells(3, 3) = "fs"

            SpursSheet.Cells(1, 2) = SpurArea
            SpursSheet.Cells(2, 2) = SpurPower
            SpursSheet.Cells(3, 2) = SpurJitter

            If (Spurs.Fden > 1) Then
                SpursSheet.range("X1").font.bold = True
                SpursSheet.cells(1, 24) = "MASH Sequence"
                For i = 0 To Spurs.SequenceLength - 1
                    SpursSheet.cells(2 + i, 24) = Spurs.Sequence(i)
                Next
            End If



        End If

        '   Show Legends
        If ShowLegend_Fpd Then
            frm.chart_SP_Primary.Series("Phase Detector").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Phase Detector").IsVisibleInLegend = False
        End If

        If ShowLegend1_FvcoModFosc Then
            frm.chart_SP_Primary.Series("Fvco%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fvco%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFosc Then
            frm.chart_SP_Decomposition.Series("Fvco%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend1_FvcoModFpd Then
            frm.chart_SP_Primary.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFpd Then
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend1_FoutModFosc Then
            frm.chart_SP_Primary.Series("Fout%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fout%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend2_FoutModFosc Then
            frm.chart_SP_Decomposition.Series("Fout%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fout%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend_IBS Then
            frm.chart_SP_Primary.Series("Integer Boundary").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Integer Boundary").IsVisibleInLegend = False
        End If

        If ShowLegend_PrimFrac Then
            frm.chart_SP_Primary.Series("Primary Fractional").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Primary Fractional").IsVisibleInLegend = False
        End If

        If ShowLegend_SubFrac Then
            frm.chart_SP_Primary.Series("Sub Fractional").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Sub Fractional").IsVisibleInLegend = False
        End If

        If ShowLegend_MASH_Linear Then
            frm.chart_SP_Decomposition.Series("MASH_Linear").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_Linear").IsVisibleInLegend = False
        End If

        If ShowLegend_MASH_Nonlinear Then
            frm.chart_SP_Decomposition.Series("MASH_NonLinear").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_NonLinear").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFpd Then
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend_SpurShaping Then
            frm.chart_SP_Decomposition.Series("MASH_SpurShaping").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_SpurShaping").IsVisibleInLegend = False
        End If

        If bCancel Then
            MsgBox("Spur simulating exiting early because fraction is too large and does not simplify. Either increase timeout count, decrease max spur offset, or simplify fraction to simulate.")
            frm.txtbox_Status_Simulation.Text = "Spur Simulation executed due to timeout."
        End If
    End Sub
    Sub UpdateSpursTab_Old(ByRef frm As TIPLLatinumForm, SpursSheet As Object)
        Dim Filter As LoopFilter, Offset As Double
        Dim Rolloff As Double, VCO_Gain As Double
        Dim a As Double, b As Double, x As Double, y As Double, z As Double, i As Integer, SubFractionalDivisor As Long, TotalSpur As Double
        Dim Fpd_BPS As Double, Fpd_CPLeakage As Double, Fpd_VCOXtalk As Double

        Dim Fvco As Double, Fosc As Double, Fout As Double
        Dim IBS_InBand_FOM As Double
        Dim ActiveRow As Integer, Spurs As FractionalSpurInfo, SpurShaping As Double, SpurArea As Double, DitheredSpurs As FractionalSpurInfo
        Dim SpurPower As Double, SpurJitter As Double, MinOffset As Double, MaxOffset As Double
        Dim FvcoModFpdInBand As Double, FvcoModFpdOutband As Double
        Dim FvcoModFoscInband As Double, FvcoModFoscOutband As Double, FvcoModFoscOffset As Double, FvcoModFoscSpur As Double, FvcoModFoscFound As Boolean
        Dim FoutModFoscInband As Double, FoutModFoscOutband As Double, FoutModFoscOffset As Double, FoutModFoscSpur As Double, FoutModFoscFound As Boolean
        Dim i_Spur1 As Long, i_Spur2 As Long, i_Spur3 As Long, i_IBS As Long, i_FvcoModFosc As Long, i_FoutModFosc As Long, i_FvcoModFpd As Long



        Dim Spur_Worst As Double

        Dim Spur As Double, SpurType As String
        Dim NumSpurMechanisms As Integer, SpurMechanism(10) As String, SpurMechanismSpur(10) As Double
        Dim Ymin As Double, Ymax As Double, Xmin As Double, Xmax As Double
        Dim ShowLegend_Fpd As Boolean, ShowLegend_IBS As Boolean, ShowLegend_PrimFrac As Boolean, ShowLegend_SubFrac As Boolean
        Dim ShowLegend_PFD_Leakage As Boolean, ShowLegend_PFD_Pulse As Boolean, ShowLegend_PFD_VCOXtalk As Boolean, ShowLegend_MASH_Linear As Boolean, ShowLegend_MASH_Nonlinear As Boolean, ShowLegend_SpurShaping As Boolean
        Dim ShowLegend1_FvcoModFpd As Boolean, ShowLegend1_FvcoModFosc As Boolean, ShowLegend1_FoutModFosc As Double, ShowLegend2_FvcoModFpd As Boolean, ShowLegend2_FvcoModFosc As Boolean, ShowLegend2_FoutModFosc As Double
        Dim QuitTimer As Long, MaxTimeout As Long, bCancel As Boolean

        QuitTimer = TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour
        MaxTimeout = CLng(frm.txtbox_Diagram_MaxCalcTime.Text)
        bCancel = False

        SpurType = "Null"
        ShowLegend_Fpd = False
        ShowLegend_IBS = False
        ShowLegend_PrimFrac = False
        ShowLegend_SubFrac = False

        ShowLegend1_FvcoModFosc = False
        ShowLegend1_FvcoModFpd = False
        ShowLegend1_FoutModFosc = False

        ShowLegend2_FvcoModFosc = False
        ShowLegend2_FvcoModFpd = False
        ShowLegend2_FoutModFosc = False

        ShowLegend_MASH_Linear = False
        ShowLegend_MASH_Nonlinear = False
        ShowLegend_PFD_Leakage = False
        ShowLegend_PFD_Pulse = False
        ShowLegend_PFD_VCOXtalk = False
        ShowLegend_SpurShaping = False

        '   Hide all Spur text boxes and then unhide later if needed
        frm.txtbox_SP_Offset_Fpd.Hide()
        frm.txtbox_SP_Fpd.Hide()
        frm.txtbox_SP_CL_Fpd.Hide()
        frm.txtbox_SP_VCOG_Fpd.Hide()
        frm.txtbox_SP_Fpd_M1.Hide()
        frm.txtbox_SP_Fpd_MS1.Hide()
        frm.txtbox_SP_Fpd_M2.Hide()
        frm.txtbox_SP_Fpd_MS2.Hide()
        frm.txtbox_SP_Fpd_M3.Hide()
        frm.txtbox_SP_Fpd_MS3.Hide()
        frm.lbl_SP_Type_Fpd.Hide()

        frm.txtbox_SP_Offset_Fpd2.Hide()
        frm.txtbox_SP_Fpd2.Hide()
        frm.txtbox_SP_CL_Fpd2.Hide()
        frm.txtbox_SP_VCOG_Fpd2.Hide()
        frm.txtbox_SP_Fpd2_M1.Hide()
        frm.txtbox_SP_Fpd2_MS1.Hide()
        frm.txtbox_SP_Fpd2_M2.Hide()
        frm.txtbox_SP_Fpd2_MS2.Hide()
        frm.txtbox_SP_Fpd2_M3.Hide()
        frm.txtbox_SP_Fpd2_MS3.Hide()
        frm.lbl_SP_Type_Fpd2.Hide()

        frm.txtbox_SP_Offset_Fpd3.Hide()
        frm.txtbox_SP_Fpd3.Hide()
        frm.txtbox_SP_CL_Fpd3.Hide()
        frm.txtbox_SP_VCOG_Fpd3.Hide()
        frm.txtbox_SP_Fpd3_M1.Hide()
        frm.txtbox_SP_Fpd3_MS1.Hide()
        frm.txtbox_SP_Fpd3_M2.Hide()
        frm.txtbox_SP_Fpd3_MS2.Hide()
        frm.txtbox_SP_Fpd3_M3.Hide()
        frm.txtbox_SP_Fpd3_MS3.Hide()
        frm.lbl_SP_Type_Fpd3.Hide()

        frm.txtbox_SP_Offset_IBS.Hide()
        frm.txtbox_SP_IBS.Hide()
        frm.txtbox_SP_CL_IBS.Hide()
        frm.txtbox_SP_VCOG_IBS.Hide()
        frm.txtbox_SP_IBS_M1.Hide()
        frm.txtbox_SP_IBS_MS1.Hide()
        frm.txtbox_SP_IBS_M2.Hide()
        frm.txtbox_SP_IBS_MS2.Hide()
        frm.txtbox_SP_IBS_M3.Hide()
        frm.txtbox_SP_IBS_MS3.Hide()
        frm.lbl_SP_Type_IBS.Hide()

        frm.txtbox_SP_Spur1.Hide()
        frm.txtbox_SP_CL_Spur1.Hide()
        frm.txtbox_SP_VCOG_Spur1.Hide()
        frm.txtbox_SP_Spur1_M1.Hide()
        frm.txtbox_SP_Spur1_MS1.Hide()
        frm.txtbox_SP_Spur1_M2.Hide()
        frm.txtbox_SP_Spur1_MS2.Hide()
        frm.txtbox_SP_Spur1_M3.Hide()
        frm.txtbox_SP_Spur1_MS3.Hide()
        frm.txtbox_SP_Type_Spur1.Hide()

        frm.txtbox_SP_Spur2.Hide()
        frm.txtbox_SP_CL_Spur2.Hide()
        frm.txtbox_SP_VCOG_Spur2.Hide()
        frm.txtbox_SP_Spur2_M1.Hide()
        frm.txtbox_SP_Spur2_MS1.Hide()
        frm.txtbox_SP_Spur2_M2.Hide()
        frm.txtbox_SP_Spur2_MS2.Hide()
        frm.txtbox_SP_Spur2_M3.Hide()
        frm.txtbox_SP_Spur2_MS3.Hide()
        frm.txtbox_SP_Type_Spur2.Hide()

        frm.txtbox_SP_Spur3.Hide()
        frm.txtbox_SP_CL_Spur3.Hide()
        frm.txtbox_SP_VCOG_Spur3.Hide()
        frm.txtbox_SP_Spur3_M1.Hide()
        frm.txtbox_SP_Spur3_MS1.Hide()
        frm.txtbox_SP_Spur3_M2.Hide()
        frm.txtbox_SP_Spur3_MS2.Hide()
        frm.txtbox_SP_Spur3_M3.Hide()
        frm.txtbox_SP_Spur3_MS3.Hide()
        frm.txtbox_SP_Type_Spur3.Hide()

        Spur_Worst = -1000
        frm.txtbox_SP_Worst.Hide()
        frm.txtbox_SP_CL_Worst.Hide()
        frm.txtbox_SP_VCOG_Worst.Hide()
        frm.txtbox_SP_Worst_M1.Hide()
        frm.txtbox_SP_Worst_MS1.Hide()
        frm.txtbox_SP_Worst_M2.Hide()
        frm.txtbox_SP_Worst_MS2.Hide()
        frm.txtbox_SP_Worst_M3.Hide()
        frm.txtbox_SP_Worst_MS3.Hide()
        frm.lbl_SP_Type_Worst.Hide()

        frm.chart_SP_Primary.Series("Phase Detector").Points.Clear()
        frm.chart_SP_Primary.Series("Integer Boundary").Points.Clear()
        frm.chart_SP_Primary.Series("Primary Fractional").Points.Clear()
        frm.chart_SP_Primary.Series("Sub Fractional").Points.Clear()
        frm.chart_SP_Primary.Series("Fvco%Fosc").Points.Clear()
        frm.chart_SP_Primary.Series("Fvco%Fpd").Points.Clear()
        frm.chart_SP_Primary.Series("Fout%Fosc").Points.Clear()

        frm.chart_SP_Decomposition.Series("PFD_Leakage").Points.Clear()
        frm.chart_SP_Decomposition.Series("PFD_Pulse").Points.Clear()
        frm.chart_SP_Decomposition.Series("PFD_VCOXtalk").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_Linear").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_NonLinear").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fvco%Fpd").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.Clear()
        frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.Clear()
        frm.chart_SP_Decomposition.Series("MASH_SpurShaping").Points.Clear()

        Filter = GetFilterValues(frm)
        Call CalculateFilterCharacteristics(Filter)
        If Filter.Type = "Undefined" Then Exit Sub

        '   Get Info From Tab
        Fpd_BPS = Convert.ToDouble(frm.txtbox_SP_Fpd_BasePulse.Text)
        Fpd_CPLeakage = Convert.ToDouble(frm.txtbox_SP_Fpd_Leakage.Text)
        Fpd_VCOXtalk = Convert.ToDouble(frm.txtbox_SP_Fpd_OutBand.Text)

        IBS_InBand_FOM = CDbl(frm.txtbox_SP_IBS_InBand.Text)
        FvcoModFpdInBand = CDbl(frm.txtbox_SP_XTALK_FvcoModFpd_InBand.Text)
        FvcoModFpdOutband = Convert.ToDouble(frm.txtbox_SP_XTALK_FvcoModFpd_OutBand.Text)

        FvcoModFoscInband = CDbl(frm.txtbox_SP_XTALK_FvcoModFosc_InBand.Text)
        FvcoModFoscOutband = CDbl(frm.txtbox_SP_XTALK_FvcoModFosc_OutBand.Text)

        FoutModFoscInband = CDbl(frm.txtbox_SP_XTALK_FoutModFosc_InBand.Text)
        FoutModFoscOutband = CDbl(frm.txtbox_SP_XTALK_FoutModFosc_Outband.Text)

        Fosc = Convert.ToDouble(frm.txtbox_Diagram_Fosc.Text) * 1000000.0#
        Fvco = Convert.ToDouble(frm.txtbox_Diagram_Fvco.Text) * 1000000.0#
        Fout = Convert.ToDouble(frm.txtbox_Diagram_Fout.Text) * 1000000.0#

        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") Then
            Spurs.OutputDivide = 1.0 / Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        Else
            Spurs.OutputDivide = Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        End If

        If frm.cmb_Diagram_PreN.Text = "" Then
            Spurs.PreNdivide = 1
        Else
            Spurs.PreNdivide = CInt(frm.cmb_Diagram_PreN.Text)
        End If

        If Spurs.PreNdivide < 1 Then Spurs.PreNdivide = 1

        If frm.chkbox_SP_InjectMASHClockDistortion.Checked Then
            Spurs.FeedbackDivide = Filter.N
        Else
            Spurs.FeedbackDivide = 0
        End If

        '   Get Order and Dither
        Spurs.Order = Convert.ToInt16(frm.cmb_Diagram_FractionalOrder.Text)
        Spurs.Dither = Convert.ToDouble(frm.txtbox_Diagram_Randomization.Text) / 100
        If Spurs.Dither > 1 Then
            Spurs.Dither = 1
        ElseIf Spurs.Dither < 0 Then
            Spurs.Dither = 0
        End If

        '   Simplify Fnum and Fden
        Spurs.Fnum = Convert.ToInt64(frm.txtbox_Diagram_Fnum.Text)
        Spurs.Fden = Convert.ToInt64(frm.txtbox_Diagram_Fden.Text)

        '   Get Seeds
        Spurs.Seed0 = Convert.ToInt64(frm.txtbox_SP_Seed0.Text)
        Spurs.Seed1 = Convert.ToInt64(frm.txtbox_SP_Seed1.Text)

        If frm.chkbox_SP_ShowMASHShaping.Checked Then
            ShowLegend_SpurShaping = True
        Else
            ShowLegend_SpurShaping = False
        End If

        Call FixPLLFraction(Spurs.Order, Spurs.Dither, Spurs.Fnum, Spurs.Fden, Spurs.Seed0, Spurs.Seed1)

        '   Calculate the Sub-fractional Divisor
        SubFractionalDivisor = 1
        If Spurs.Order > 1 And Spurs.Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        If Spurs.Order > 2 And Spurs.Fden Mod 3 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 3
        End If

        If Spurs.Order > 3 And Spurs.Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        '   Calculate Fractional Sequence Length
        Spurs.SequenceLength = SubFractionalDivisor * Spurs.Fden
        If Spurs.Seed0 + Spurs.Seed1 = 0 Then
            ReDim Spurs.Sequence(Spurs.SequenceLength)
        Else
            ReDim Spurs.Sequence(Spurs.SequenceLength + 10)
        End If


        '   Find Index of Integer Boundary Spur
        If 2 * Spurs.Fnum < Spurs.Fden Then
            i_IBS = CLng(Spurs.Fnum * Spurs.SequenceLength * 1.0 / Spurs.Fden)
        Else
            i_IBS = CLng((Spurs.Fden - Spurs.Fnum) * Spurs.SequenceLength * 1.0 / Spurs.Fden)
        End If

        '   Find Index of Fvco%Fpd Spur
        i_FvcoModFpd = i_IBS * Spurs.PreNdivide
        i_FvcoModFpd = i_FvcoModFpd Mod Spurs.SequenceLength

        If i_FvcoModFpd * 2 > Spurs.SequenceLength Then
            i_FvcoModFpd = Spurs.SequenceLength - i_FvcoModFpd
        End If

        '   Find Index of Fvco%Fosc Spur
        FvcoModFoscOffset = Math.Abs(Fosc * Math.Round(Fvco / Fosc) - Fvco)
        If FvcoModFoscOffset > Fosc / 2 Then
            FvcoModFoscOffset = Fosc - FvcoModFoscOffset
        End If

        If FvcoModFoscOffset < 0.5 Then
            FvcoModFoscOffset = 0
            FvcoModFoscSpur = -1000
            i_FvcoModFosc = -1
        Else
            i_FvcoModFosc = CLng(Spurs.SequenceLength * FvcoModFoscOffset / Filter.Fpd)

            If Math.Abs(i_FvcoModFosc * 1.0 - Spurs.SequenceLength * FvcoModFoscOffset / Filter.Fpd) > 0.1 Then
                '   If spur offset is not included in the sequence, then set index to -1;  will calculate later
                i_FvcoModFosc = -1
            End If

            VCO_Gain = 20 * Math.Log10(VCOGain(FvcoModFoscOffset * 2 * Math.PI, Filter))
            Rolloff = 2 * Convert2dB(ClosedLoopGain(FvcoModFoscOffset * 2 * Math.PI, Filter) / Filter.N)
            a = FvcoModFoscInband + Rolloff - 20 * Math.Log10(Filter.D)
            b = FvcoModFoscOutband + VCO_Gain - 20 * Math.Log10(Filter.D) - 20 * Math.Log10(FvcoModFoscOffset / 1000000.0)
            FvcoModFoscSpur = Convert2dB(10 ^ (a / 10) + 10 ^ (b / 10))
        End If

        '   Find Index and Amplitude of Fout%Fosc Spur
        FoutModFoscOffset = Math.Abs(Fosc * Math.Round(Fout / Fosc) - Fout)
        If FoutModFoscOffset > Fosc / 2 Then
            FoutModFoscOffset = Fosc - FoutModFoscOffset
        End If

        If FoutModFoscOffset < 0.5 Then
            FoutModFoscOffset = 0
            FoutModFoscSpur = -1000
            i_FoutModFosc = -1
        Else
            i_FoutModFosc = CLng(Spurs.SequenceLength * FoutModFoscOffset / Filter.Fpd)

            If Math.Abs(i_FoutModFosc * 1.0 - Spurs.SequenceLength * FoutModFoscOffset / Filter.Fpd) > 0.1 Then
                '   If spur offset is not included in the sequence, then set index to -1;  will calculate later
                i_FoutModFosc = -1
            End If

            Rolloff = 2 * Convert2dB(ClosedLoopGain(FoutModFoscOffset * 2 * Math.PI, Filter) / Filter.N)
            a = FoutModFoscInband + Rolloff - 20 * Math.Log10(Filter.D)
            b = FoutModFoscOutband + VCO_Gain - 20 * Math.Log10(Filter.D) - 20 * Math.Log10(FoutModFoscOffset / 1000000.0)
            FoutModFoscSpur = Convert2dB(10 ^ (a / 10) + 10 ^ (b / 10))
        End If

        '   Calculate Display Range
        Xmin = CDbl(frm.txtbox_SP_Xmin.Text)
        Xmax = CDbl(frm.txtbox_SP_Xmax.Text)

        frm.chart_SP_Primary.ChartAreas(0).AxisX.Minimum = Xmin
        frm.chart_SP_Decomposition.ChartAreas(0).AxisX.Minimum = Xmin
        frm.chart_SP_Primary.ChartAreas(0).AxisX.Maximum = Xmax
        frm.chart_SP_Decomposition.ChartAreas(0).AxisX.Maximum = Xmax

        Spurs.DisplaySequenceLength = Math.Ceiling(Spurs.SequenceLength * Xmax * 1000.0 * Spurs.PreNdivide / Filter.Fpd)
        ReDim Spurs.Spur(Spurs.DisplaySequenceLength)
        ReDim DitheredSpurs.Spur(Spurs.DisplaySequenceLength)

        '   Get User Offsets
        i_Spur1 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset1.Text) / Filter.Fpd)
        i_Spur2 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset2.Text) / Filter.Fpd)
        i_Spur3 = CLng(1000 * Spurs.SequenceLength * CDbl(frm.txtbox_SP_Offset3.Text) / Filter.Fpd)


        MinOffset = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Lower.Text) * 1000
        MaxOffset = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Upper.Text) * 1000000.0


        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            SpursSheet.Range("A1:X1").ColumnWidth = 16
            SpursSheet.Range("A5:X5").Font.Bold = True

            SpursSheet.Range("A5").Value = "Offset (kHz)"
            SpursSheet.Range("B5").Value = "Type"
            SpursSheet.Range("C5").Value = "Total Spur (dBc)"

            SpursSheet.Range("E5").Value = "Rolloff"
            SpursSheet.Range("F5").Value = "VCOGain"

            SpursSheet.Range("H5").Value = "M1"
            SpursSheet.Range("I5").Value = "S1"

            SpursSheet.Range("J5").Value = "M2"
            SpursSheet.Range("K5").Value = "S2"

            SpursSheet.Range("L5").Value = "M3"
            SpursSheet.Range("M5").Value = "S3"

            SpursSheet.Range("N5").Value = "M4"
            SpursSheet.Range("O5").Value = "S4"

            SpursSheet.Range("P5").Value = "M5"
            SpursSheet.Range("Q5").Value = "S5"

            ActiveRow = 6
        End If

        '   Do First Phase Detector Spur
        Offset = Filter.Fpd
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(1.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(1.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd.Show()
        frm.txtbox_SP_CL_Fpd.Show()
        frm.txtbox_SP_Fpd.Show()
        frm.txtbox_SP_VCOG_Fpd.Show()
        frm.lbl_SP_Type_Fpd.Show()

        frm.txtbox_SP_Offset_Fpd.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd.Text = Math.Round(VCO_Gain, 1)



        If x > -500 Then
            frm.txtbox_SP_Fpd_M1.Show()
            frm.txtbox_SP_Fpd_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd_MS1.Show()
            frm.txtbox_SP_Fpd_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd_M2.Show()
            frm.txtbox_SP_Fpd_MS2.Show()
            frm.txtbox_SP_Fpd_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd_M3.Show()
            frm.txtbox_SP_Fpd_MS3.Show()
            frm.txtbox_SP_Fpd_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd_MS3.Text = z.ToString("####.#")
        End If

        '   Do Second Fpd Spur
        Offset = Filter.Fpd * 2
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(2.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(2.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd2.Show()
        frm.txtbox_SP_CL_Fpd2.Show()
        frm.txtbox_SP_Fpd2.Show()
        frm.txtbox_SP_VCOG_Fpd2.Show()
        frm.lbl_SP_Type_Fpd2.Show()

        frm.txtbox_SP_Offset_Fpd2.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd2.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd2.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd2.Text = Math.Round(VCO_Gain, 1)


        If x > -500 Then
            frm.txtbox_SP_Fpd2_M1.Show()
            frm.txtbox_SP_Fpd2_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd2_MS1.Show()
            frm.txtbox_SP_Fpd2_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd2_M2.Show()
            frm.txtbox_SP_Fpd2_MS2.Show()
            frm.txtbox_SP_Fpd2_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd2_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd2_M3.Show()
            frm.txtbox_SP_Fpd2_MS3.Show()
            frm.txtbox_SP_Fpd2_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd2_MS3.Text = z.ToString("####.#")
        End If

        '   Do Third Fpd Spur
        Offset = Filter.Fpd * 3
        Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
        VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))

        x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        y = Fpd_BPS - 20 * Math.Log10(3.0) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
        z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(3.0) - 20 * Math.Log10(Filter.D)

        Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))

        frm.txtbox_SP_Offset_Fpd3.Show()
        frm.txtbox_SP_CL_Fpd3.Show()
        frm.txtbox_SP_Fpd3.Show()
        frm.txtbox_SP_VCOG_Fpd3.Show()
        frm.lbl_SP_Type_Fpd3.Show()

        frm.txtbox_SP_Offset_Fpd3.Text = (Offset / 1000).ToString("####.#")
        frm.txtbox_SP_Fpd3.Text = Spur.ToString("####.#")

        frm.txtbox_SP_CL_Fpd3.Text = Rolloff.ToString("####.#")
        frm.txtbox_SP_VCOG_Fpd3.Text = Math.Round(VCO_Gain, 1)

        If x > -500 Then
            frm.txtbox_SP_Fpd3_M1.Show()
            frm.txtbox_SP_Fpd3_M1.Text = "Leakage"
            frm.txtbox_SP_Fpd3_MS1.Show()
            frm.txtbox_SP_Fpd3_MS1.Text = x.ToString("####.#")
        End If

        If y > -500 Then
            frm.txtbox_SP_Fpd3_M2.Show()
            frm.txtbox_SP_Fpd3_MS2.Show()
            frm.txtbox_SP_Fpd3_M2.Text = "Pulse"
            frm.txtbox_SP_Fpd3_MS2.Text = y.ToString("####.#")
        End If

        If z > -500 Then
            frm.txtbox_SP_Fpd3_M3.Show()
            frm.txtbox_SP_Fpd3_MS3.Show()
            frm.txtbox_SP_Fpd3_M3.Text = "VCOXtalk"
            frm.txtbox_SP_Fpd3_MS3.Text = z.ToString("####.#")
        End If


        If (Spurs.Fden > 1) And (Spurs.Order > 0) Then
            '   Do Dithered Spurs
            DitheredSpurs = Spurs
            DitheredSpurs.Dither = 1

            Call GenerateDitheredFractionalSpurs(frm, DitheredSpurs, bCancel, QuitTimer, MaxTimeout)

            '   Do Fractional Spurs
            Call GenerateFractionalSpurs(frm, Spurs, bCancel, QuitTimer, MaxTimeout)


        End If


        If bCancel Then
            Spurs.Fden = 1
            Spurs.DisplaySequenceLength = 1
        End If

        Ymin = 1000000000000.0
        Ymax = -1000
        SpurArea = 0
        FoutModFoscFound = False
        FvcoModFoscFound = False

        For i = 1 To Spurs.DisplaySequenceLength

            Offset = Filter.Fpd / Spurs.SequenceLength * i
            Rolloff = 2 * Convert2dB(ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N)
            VCO_Gain = 2 * Convert2dB(VCOGain(Offset * 2 * Math.PI, Filter))
            NumSpurMechanisms = 0

            '   Do SpurShaping
            If (Spurs.Order > 0) And (Spurs.Fden > 1) Then
                SpurShaping = (2 * Math.PI) ^ 2 * (2 * Math.Sin(Math.PI * Offset / Filter.Fpd)) ^ (2 * (Spurs.Order - 1)) / (12 * Filter.Fpd) * (Filter.Fpd / Spurs.SequenceLength)
                If frm.chkbox_SP_ShowMASHShaping.Checked Then
                    frm.chart_SP_Decomposition.Series("MASH_SpurShaping").Points.AddXY(Offset / 1000, Convert2dB(SpurShaping) + Rolloff)
                End If
            End If

            '   Fvco%Fosc Spur
            If (i = i_FvcoModFosc) Then
                FvcoModFoscFound = True
                If FvcoModFoscSpur > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fvco%Fosc"
                    SpurMechanismSpur(NumSpurMechanisms) = FvcoModFoscSpur
                End If
            End If

            '   Fout%Fosc Spur
            If (i = i_FoutModFosc) Then
                FoutModFoscFound = True
                If FoutModFoscSpur > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fout%Fosc"
                    SpurMechanismSpur(NumSpurMechanisms) = FoutModFoscSpur
                End If
            End If


            If (i Mod Spurs.SequenceLength) = 0 Then
                '   Fpd Spurs
                x = 16 + 20 * Math.Log(Fpd_CPLeakage * 0.000000001 / Filter.Kpd) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
                y = Fpd_BPS - 20 * Math.Log10(i * 1.0 / Spurs.SequenceLength) + Rolloff + 20 * Math.Log(Filter.N) / Math.Log(10.0#) + 40 * Math.Log(Filter.Fpd) / Math.Log(10.0#) - 20 * Math.Log10(Filter.D)
                z = Fpd_VCOXtalk + VCO_Gain - 20 * Math.Log10(i * 1.0 / Spurs.SequenceLength) - 20 * Math.Log10(Filter.D)

                Spur = Convert2dB(10 ^ (x / 10) + 10 ^ (y / 10) + 10 ^ (z / 10))
                If Spur > -500 Then

                    If x > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_Leakage"
                        SpurMechanismSpur(NumSpurMechanisms) = x
                    End If
                    If y > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_Pulse"
                        SpurMechanismSpur(NumSpurMechanisms) = y
                    End If
                    If z > -500 Then
                        NumSpurMechanisms = NumSpurMechanisms + 1
                        SpurMechanism(NumSpurMechanisms) = "PFD_VCOXtalk"
                        SpurMechanismSpur(NumSpurMechanisms) = z
                    End If

                End If

            ElseIf (Spurs.Order > 0) And (Spurs.Fden > 1) Then
                '   x  =   MASH Spur, sum of:   a=MASH-Linear, b=MASH_NonLinear, y = Fvco%Fpd

                '   MASH_Linear
                a = Spurs.Spur(i) + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)

                '   Modify MASH_Linear Spur with Dithering
                If (Spurs.Dither > 0.01) Then
                    b = DitheredSpurs.Spur(i) + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)

                    '   Sub-Fractional Spurs are averaged with Zero, Primary-Fractional Spurs are averaged with SpurShaping
                    If (0 = i Mod SubFractionalDivisor) Then
                        '  MASH-Linear Primary Fractional Spurs are averaged with SpurShaping
                        a = a * (1 - Spurs.Dither) + b * Spurs.Dither
                    Else
                        '   MASH_Linear sub-fractional spurs are averaged down to 0
                        If Spurs.Dither > 0.99 Then
                            a = -1000
                        Else
                            a = a + 10 * Math.Log10(1 - Spurs.Dither)
                        End If
                    End If
                End If


                '   IBS and FvcoModFpd_InBand
                b = -1000
                If (i = i_IBS) Then
                    b = IBS_InBand_FOM + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)
                End If

                '       y   =   Fvco%Fpd Spur
                If (i = i_FvcoModFpd) Then
                    y = FvcoModFpdOutband + VCO_Gain - 20 * Math.Log10(Offset / 1000000) - 20 * Math.Log10(Filter.D)

                    '   Also add component to IBS spur
                    If (i = i_IBS) And (FvcoModFpdInBand > -500) Then
                        x = FvcoModFpdInBand + Rolloff - 20 * Math.Log10(Filter.D) + 20 * Math.Log10(Spurs.PreNdivide)
                        If (x > b) Then
                            b = x
                        End If
                        x = -1000
                    End If
                Else
                    y = -1000
                End If


                If a > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "MASH_Linear"
                    SpurMechanismSpur(NumSpurMechanisms) = a
                End If

                If b > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "MASH_NonLinear"
                    SpurMechanismSpur(NumSpurMechanisms) = b
                End If

                If y > -500 Then
                    NumSpurMechanisms = NumSpurMechanisms + 1
                    SpurMechanism(NumSpurMechanisms) = "Fvco%Fpd"
                    SpurMechanismSpur(NumSpurMechanisms) = y
                End If
            End If

            '   Calculate the total Spur
            TotalSpur = 0
            For j = 1 To NumSpurMechanisms
                If SpurMechanismSpur(j) > -500 Then
                    TotalSpur = TotalSpur + 10 ^ (SpurMechanismSpur(j) / 10)
                End If
            Next

            If (Offset > MinOffset - 1) And (Offset < MaxOffset + 1) Then
                SpurArea = SpurArea + TotalSpur
            End If

            TotalSpur = Convert2dB(TotalSpur)

            If TotalSpur > -500 Then

                '   Add to Phase Noise Graph if requested
                If frm.chkbox_PN_Spurs_Include.Checked Then
                    frm.chart_PN_Primary.Series("Spurs").Points.AddXY(Offset, TotalSpur)
                End If

                '   Get Min/Max Info for Chart
                If TotalSpur > Ymax Then Ymax = TotalSpur
                If TotalSpur < Ymin Then Ymin = TotalSpur

                '   Determine Spur Type and Add to Chart
                If (i Mod Spurs.SequenceLength) = 0 Then
                    If i = Spurs.SequenceLength Then
                        SpurType = "Fpd"
                    Else
                        SpurType = "Fpd (x" + CStr(i_Spur2 / Spurs.SequenceLength) + ")"
                    End If
                    frm.chart_SP_Primary.Series("Phase Detector").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_Fpd = True
                ElseIf i = i_IBS Then
                    SpurType = "IBS"
                    frm.chart_SP_Primary.Series("Integer Boundary").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_IBS = True
                ElseIf i = i_FvcoModFpd Then
                    SpurType = "Fvco%Fpd"
                    frm.chart_SP_Primary.Series("Fvco%Fpd").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FvcoModFpd = True
                ElseIf i = i_FvcoModFosc Then
                    SpurType = "Fvco%Fosc"
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FvcoModFosc = True
                    '             ElseIf Math.Abs(Offset - FoutModFoscOffset / 1000) < 0.00001 Then
                ElseIf i = i_FoutModFosc Then
                    SpurType = "Fout%Fosc"
                    frm.chart_SP_Primary.Series("Fout%Fosc").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend1_FoutModFosc = True
                ElseIf (i Mod SubFractionalDivisor) = 0 Then
                    SpurType = "Prim Frac"
                    frm.chart_SP_Primary.Series("Primary Fractional").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_PrimFrac = True
                Else
                    SpurType = "Sub Frac"
                    frm.chart_SP_Primary.Series("Sub Fractional").Points.AddXY(Offset / 1000, TotalSpur)
                    ShowLegend_SubFrac = True
                End If

                '   Add Spur by Mechanism to SpursGraph2
                For j = 1 To NumSpurMechanisms
                    If SpurMechanism(j) = "PFD_Leakage" Then
                        frm.chart_SP_Decomposition.Series("PFD_Leakage").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_Leakage = True

                    ElseIf SpurMechanism(j) = "PFD_Pulse" Then
                        frm.chart_SP_Decomposition.Series("PFD_Pulse").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_Pulse = True

                    ElseIf SpurMechanism(j) = "PFD_VCOXtalk" Then
                        frm.chart_SP_Decomposition.Series("PFD_VCOXtalk").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_PFD_VCOXtalk = True

                    ElseIf SpurMechanism(j) = "MASH_Linear" Then
                        frm.chart_SP_Decomposition.Series("MASH_Linear").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_MASH_Linear = True

                    ElseIf SpurMechanism(j) = "MASH_NonLinear" Then
                        frm.chart_SP_Decomposition.Series("MASH_NonLinear").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend_MASH_Nonlinear = True

                    ElseIf SpurMechanism(j) = "Fvco%Fpd" Then
                        frm.chart_SP_Decomposition.Series("Fvco%Fpd").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))
                        ShowLegend2_FvcoModFpd = True

                    ElseIf SpurMechanism(j) = "Fvco%Fosc" Then
                        frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))

                    ElseIf SpurMechanism(j) = "Fout%Fosc" Then
                        frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.AddXY(Offset / 1000, SpurMechanismSpur(j))

                    End If
                Next

                If i = i_IBS Then
                    frm.txtbox_SP_Offset_IBS.Show()
                    frm.txtbox_SP_CL_IBS.Show()
                    frm.txtbox_SP_IBS.Show()
                    frm.txtbox_SP_VCOG_IBS.Show()
                    frm.lbl_SP_Type_IBS.Show()

                    frm.txtbox_SP_Offset_IBS.Text = (Offset / 1000).ToString("####.#")
                    frm.txtbox_SP_IBS.Text = (TotalSpur).ToString("####.#")
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_IBS.Text = "0"
                    Else
                        frm.txtbox_SP_CL_IBS.Text = Rolloff.ToString("####.#")
                    End If

                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_IBS.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_IBS.Text = VCO_Gain.ToString("####.#")
                    End If


                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_IBS_M1.Show()
                        frm.txtbox_SP_IBS_MS1.Show()
                        frm.txtbox_SP_IBS_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_IBS_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_IBS_M2.Show()
                        frm.txtbox_SP_IBS_MS2.Show()
                        frm.txtbox_SP_IBS_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_IBS_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_IBS_M3.Show()
                        frm.txtbox_SP_IBS_MS3.Show()
                        frm.txtbox_SP_IBS_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_IBS_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_IBS_M3.Show()
                        frm.txtbox_SP_IBS_MS3.Show()
                        frm.txtbox_SP_IBS_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_IBS_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If

                End If

                If i = i_Spur1 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur1.Show()
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Show()

                    frm.txtbox_SP_Spur1.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset1.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur1

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur1_M1.Show()
                        frm.txtbox_SP_Spur1_MS1.Show()
                        frm.txtbox_SP_Spur1_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur1_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur1_M2.Show()
                        frm.txtbox_SP_Spur1_MS2.Show()
                        frm.txtbox_SP_Spur1_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur1_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur1_M3.Show()
                        frm.txtbox_SP_Spur1_MS3.Show()
                        frm.txtbox_SP_Spur1_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur1_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur1_M3.Show()
                        frm.txtbox_SP_Spur1_MS3.Show()
                        frm.txtbox_SP_Spur1_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur1_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If

                End If

                If i = i_Spur2 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur2.Show()
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Show()

                    frm.txtbox_SP_Spur2.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset2.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur2

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur2_M1.Show()
                        frm.txtbox_SP_Spur2_MS1.Show()
                        frm.txtbox_SP_Spur2_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur2_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur2_M2.Show()
                        frm.txtbox_SP_Spur2_MS2.Show()
                        frm.txtbox_SP_Spur2_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur2_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur2_M2.Show()
                        frm.txtbox_SP_Spur2_MS2.Show()
                        frm.txtbox_SP_Spur2_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur2_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur2_M3.Show()
                        frm.txtbox_SP_Spur2_MS3.Show()
                        frm.txtbox_SP_Spur2_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur2_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If
                End If

                If i = i_Spur3 Then
                    '   Show Boxes
                    frm.txtbox_SP_CL_Spur3.Show()
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Show()

                    frm.txtbox_SP_Spur3.Text = (TotalSpur).ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Text = SpurType
                    If (Math.Abs(Rolloff) < 0.05) Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    If (Math.Abs(VCO_Gain) < 0.05) Then
                        frm.txtbox_SP_VCOG_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    End If
                    frm.txtbox_SP_Offset3.Text = Filter.Fpd / 1000 / Spurs.SequenceLength * i_Spur3

                    If NumSpurMechanisms > 0 Then
                        frm.txtbox_SP_Spur3_M1.Show()
                        frm.txtbox_SP_Spur3_MS1.Show()
                        frm.txtbox_SP_Spur3_M1.Text = SpurMechanism(1)
                        frm.txtbox_SP_Spur3_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 1 Then
                        frm.txtbox_SP_Spur3_M2.Show()
                        frm.txtbox_SP_Spur3_MS2.Show()
                        frm.txtbox_SP_Spur3_M2.Text = SpurMechanism(2)
                        frm.txtbox_SP_Spur3_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                    End If
                    If NumSpurMechanisms = 3 Then
                        frm.txtbox_SP_Spur3_M3.Show()
                        frm.txtbox_SP_Spur3_MS3.Show()
                        frm.txtbox_SP_Spur3_M3.Text = SpurMechanism(3)
                        frm.txtbox_SP_Spur3_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                    End If
                    If NumSpurMechanisms > 3 Then
                        frm.txtbox_SP_Spur3_M3.Show()
                        frm.txtbox_SP_Spur3_MS3.Show()
                        frm.txtbox_SP_Spur3_M3.Text = "Others"
                        x = 0
                        For j = 3 To NumSpurMechanisms
                            x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                        Next
                        frm.txtbox_SP_Spur3_MS3.Text = Convert2dB(x).ToString("####.#")
                    End If
                End If


                If frm.MenuItem_Data_ExportDataToExcel.Checked Then

                    SpursSheet.cells(ActiveRow, 1) = Offset / 1000
                    SpursSheet.cells(ActiveRow, 2) = SpurType
                    SpursSheet.cells(ActiveRow, 3) = (TotalSpur).ToString("####.#")

                    SpursSheet.cells(ActiveRow, 5) = Rolloff
                    SpursSheet.cells(ActiveRow, 6) = VCO_Gain

                    For j = 1 To NumSpurMechanisms
                        SpursSheet.cells(ActiveRow, 6 + 2 * j) = SpurMechanism(j)
                        SpursSheet.cells(ActiveRow, 6 + 2 * j + 1) = SpurMechanismSpur(j).ToString("####.#")
                    Next


                    ActiveRow = ActiveRow + 1
                End If
            End If

            If (TotalSpur > Spur_Worst) And (TotalSpur > -500) And (i <> i_Spur1) And (i <> i_Spur2) And (i <> i_Spur3) And (i <> i_IBS) And (Spurs.SequenceLength > 1) Then
                Spur_Worst = TotalSpur

                frm.txtbox_SP_Worst.Show()
                frm.txtbox_SP_CL_Worst.Show()
                frm.txtbox_SP_VCOG_Worst.Show()
                frm.lbl_SP_Type_Worst.Show()


                frm.txtbox_SP_Worst.Text = (TotalSpur).ToString("####.#")
                frm.txtbox_SP_Offset_Worst.Text = (Offset / 1000).ToString("####.#")
                frm.lbl_SP_Type_Worst.Text = SpurType
                If Math.Abs(Rolloff) < 0.05 Then
                    frm.txtbox_SP_CL_Worst.Text = "0"
                Else
                    frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                End If
                If Math.Abs(VCO_Gain) < 0.05 Then
                    frm.txtbox_SP_VCOG_Worst.Text = "0"
                Else
                    frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                End If


                If NumSpurMechanisms > 0 Then
                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_MS1.Show()
                    frm.txtbox_SP_Worst_M1.Text = SpurMechanism(1)
                    frm.txtbox_SP_Worst_MS1.Text = SpurMechanismSpur(1).ToString("####.#")
                End If
                If NumSpurMechanisms > 1 Then
                    frm.txtbox_SP_Worst_M2.Show()
                    frm.txtbox_SP_Worst_MS2.Show()
                    frm.txtbox_SP_Worst_M2.Text = SpurMechanism(2)
                    frm.txtbox_SP_Worst_MS2.Text = SpurMechanismSpur(2).ToString("####.#")
                End If
                If NumSpurMechanisms = 3 Then
                    frm.txtbox_SP_Worst_M3.Show()
                    frm.txtbox_SP_Worst_MS3.Show()
                    frm.txtbox_SP_Worst_M3.Text = SpurMechanism(3)
                    frm.txtbox_SP_Worst_MS3.Text = SpurMechanismSpur(3).ToString("####.#")
                End If
                If NumSpurMechanisms > 3 Then
                    frm.txtbox_SP_Worst_M3.Show()
                    frm.txtbox_SP_Worst_MS3.Show()
                    frm.txtbox_SP_Worst_M3.Text = "Others"
                    x = 0
                    For j = 3 To NumSpurMechanisms
                        x = x + 10 ^ (SpurMechanismSpur(j) / 10)
                    Next
                    frm.txtbox_SP_Worst_MS3.Text = Convert2dB(x).ToString("####.#")
                End If
            End If

            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If


        Next i

        '   Now do one last check to ensure that Fvco%Fosc and Fout%Fout Spurs are found
        If FvcoModFoscFound = False Then
            If FvcoModFoscSpur > -500 Then
                frm.chart_SP_Decomposition.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)

                If (FvcoModFoscOffset > MinOffset - 1) And (FvcoModFoscOffset < MaxOffset + 1) Then
                    SpurArea = SpurArea + 10 ^ (FvcoModFoscSpur / 10)
                End If

                VCO_Gain = 20 * Math.Log10(VCOGain(FvcoModFoscOffset * 2 * Math.PI, Filter))
                Rolloff = 2 * Convert2dB(ClosedLoopGain(FvcoModFoscOffset * 2 * Math.PI, Filter) / Filter.N)

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset1.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_Spur1.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur1.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur1_M1.Show()
                    frm.txtbox_SP_Spur1_MS1.Show()
                    frm.txtbox_SP_Spur1_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur1_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset2.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_Spur2.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur2.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur2_M1.Show()
                    frm.txtbox_SP_Spur2_MS1.Show()
                    frm.txtbox_SP_Spur2_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur2_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FvcoModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset3.Text)) < 0.00001 Then
                    FvcoModFoscFound = True
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_Spur3.Text = FvcoModFoscSpur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Text = "Fvco%Fosc"
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur3.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur3_M1.Show()
                    frm.txtbox_SP_Spur3_MS1.Show()
                    frm.txtbox_SP_Spur3_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Spur3_MS1.Text = FvcoModFoscSpur.ToString("####.#")
                End If

                If (FvcoModFoscSpur > Spur_Worst) And Not (FvcoModFoscFound) Then
                    FvcoModFoscFound = True
                    Spur_Worst = FvcoModFoscSpur

                    frm.lbl_SP_Type_Worst.Show()
                    frm.lbl_SP_Type_Worst.Text = "Fvco%Fosc"

                    frm.txtbox_SP_Offset_Worst.Text = (FvcoModFoscOffset / 1000).ToString("####.#")

                    frm.txtbox_SP_Worst.Show()
                    frm.txtbox_SP_Worst.Text = (FvcoModFoscSpur).ToString("####.#")

                    frm.txtbox_SP_CL_Worst.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                    End If

                    frm.txtbox_SP_VCOG_Worst.Show()
                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                    End If

                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_MS1.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fvco%Fosc"
                    frm.txtbox_SP_Worst_MS1.Text = FvcoModFoscSpur.ToString("####.#")

                    frm.txtbox_SP_Worst_M2.Hide()
                    frm.txtbox_SP_Worst_MS2.Hide()
                    frm.txtbox_SP_Worst_M3.Hide()
                    frm.txtbox_SP_Worst_MS3.Hide()

                End If
            End If

            If Math.Abs(FoutModFoscOffset - FvcoModFoscOffset) < 0.0001 Then
                Spur = Convert2dB(10 ^ (FoutModFoscSpur / 10) + 10 ^ (FvcoModFoscSpur / 10))
                If Spur > -500 Then
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, Spur)
                    frm.txtbox_SP_Worst_M2.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Worst_MS2.Show()
                    frm.txtbox_SP_Worst_MS2.Text = FoutModFoscSpur.ToString("####.#")
                    FoutModFoscFound = True
                End If
            Else
                If FvcoModFoscSpur > -500 Then
                    frm.chart_SP_Primary.Series("Fvco%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)
                End If
            End If
            ShowLegend1_FvcoModFosc = True
        End If

        If FoutModFoscFound = False Then
            If FoutModFoscSpur > -500 Then
                frm.chart_SP_Decomposition.Series("Fout%Fosc").Points.AddXY(FoutModFoscOffset / 1000, FoutModFoscSpur)
                ShowLegend1_FoutModFosc = True
                ShowLegend2_FoutModFosc = True

                If (FoutModFoscOffset > MinOffset - 1) And (FoutModFoscOffset < MaxOffset + 1) Then
                    SpurArea = SpurArea + 10 ^ (FoutModFoscSpur / 10)
                End If

                If Math.Abs(FoutModFoscOffset - FvcoModFoscOffset) < 0.0001 Then
                    Spur = Convert2dB(10 ^ (FvcoModFoscSpur / 10) + 10 ^ (FoutModFoscSpur / 10))
                Else
                    Spur = FoutModFoscSpur
                End If

                VCO_Gain = 20 * Math.Log10(VCOGain(FoutModFoscOffset * 2 * Math.PI, Filter))
                Rolloff = 2 * Convert2dB(ClosedLoopGain(FoutModFoscOffset * 2 * Math.PI, Filter) / Filter.N)

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset1.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur1.Show()
                    frm.txtbox_SP_Spur1.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur1.Show()
                    frm.txtbox_SP_Type_Spur1.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur1.Show()
                    frm.txtbox_SP_VCOG_Spur1.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur1.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur1.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur1.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur1_M1.Show()
                    frm.txtbox_SP_Spur1_MS1.Show()
                    frm.txtbox_SP_Spur1_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur1_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset2.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur2.Show()
                    frm.txtbox_SP_Spur2.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur2.Show()
                    frm.txtbox_SP_Type_Spur2.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur2.Show()
                    frm.txtbox_SP_VCOG_Spur2.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur2.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur2.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur2.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur2_M1.Show()
                    frm.txtbox_SP_Spur2_MS1.Show()
                    frm.txtbox_SP_Spur2_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur2_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If Math.Abs(FoutModFoscOffset / 1000 - CDbl(frm.txtbox_SP_Offset3.Text)) < 0.00001 Then
                    FoutModFoscFound = True
                    frm.txtbox_SP_Spur3.Show()
                    frm.txtbox_SP_Spur3.Text = Spur.ToString("####.#")
                    frm.txtbox_SP_Type_Spur3.Show()
                    frm.txtbox_SP_Type_Spur3.Text = "Fout%Fosc"
                    frm.txtbox_SP_VCOG_Spur3.Show()
                    frm.txtbox_SP_VCOG_Spur3.Text = VCO_Gain.ToString("####.#")
                    frm.txtbox_SP_CL_Spur3.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Spur3.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Spur3.Text = Rolloff.ToString("####.#")
                    End If
                    frm.txtbox_SP_Spur3_M1.Show()
                    frm.txtbox_SP_Spur3_MS1.Show()
                    frm.txtbox_SP_Spur3_M1.Text = "Fout%Fosc"
                    frm.txtbox_SP_Spur3_MS1.Text = FoutModFoscSpur.ToString("####.#")
                End If

                If (FoutModFoscSpur > Spur_Worst) And Not (FoutModFoscFound) Then
                    Spur_Worst = FoutModFoscSpur

                    frm.lbl_SP_Type_Worst.Show()
                    frm.lbl_SP_Type_Worst.Text = "Fout%Fosc"

                    frm.txtbox_SP_Worst.Show()
                    frm.txtbox_SP_Worst.Text = (FoutModFoscSpur).ToString("####.#")

                    frm.txtbox_SP_CL_Worst.Show()
                    If Math.Abs(Rolloff) < 0.05 Then
                        frm.txtbox_SP_CL_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_CL_Worst.Text = Rolloff.ToString("####.#")
                    End If

                    frm.txtbox_SP_VCOG_Worst.Show()
                    If Math.Abs(VCO_Gain) < 0.05 Then
                        frm.txtbox_SP_VCOG_Worst.Text = "0"
                    Else
                        frm.txtbox_SP_VCOG_Worst.Text = VCO_Gain.ToString("####.#")
                    End If

                    frm.txtbox_SP_Offset_Worst.Text = (FoutModFoscOffset / 1000).ToString("####.#")

                    frm.txtbox_SP_Worst_M1.Show()
                    frm.txtbox_SP_Worst_M1.Text = "Fout%Fosc"

                    frm.txtbox_SP_Worst_MS1.Show()

                    frm.txtbox_SP_Worst_MS2.Text = FoutModFoscSpur.ToString("####.#")
                    ShowLegend1_FoutModFosc = True
                End If
                frm.chart_SP_Primary.Series("Fout%Fosc").Points.AddXY(FvcoModFoscOffset / 1000, FvcoModFoscSpur)

            End If
        End If




        SpurArea = 2 * SpurArea
        SpurJitter = 1.0E+15 * Math.Sqrt(SpurArea) / (2 * Math.PI * Filter.Fpd * Filter.N)
        If SpurArea < 1.0E-17 Then
            SpurPower = -1000
        Else
            SpurPower = 10 * Math.Log10(SpurArea)
        End If
        frm.txtbox_SP_SpurArea.Text = SpurArea.ToString("0.###e0")
        frm.txtbox_SP_SpurPower.Text = SpurPower.ToString("0.###")
        frm.txtbox_SP_SpurJitter.Text = SpurJitter.ToString("0.###")

        '   Set up Graph Y axis
        If frm.chkbox_SP_Autoscale.Checked Then
            Ymin = 10 * Math.Floor(Ymin / 10)
            Ymax = 10 * Math.Ceiling(Ymax / 10)
            If Ymin < -100 Then Ymin = -200
            If Ymax < Ymin + 40 Then
                Ymin = Ymin - 20
                Ymax = Ymin + 40
            End If
            frm.txtbox_SP_Ymin.Text = Ymin
            frm.txtbox_SP_Ymax.Text = Ymax
        Else
            Ymin = CDbl(frm.txtbox_SP_Ymin.Text)
            Ymax = CDbl(frm.txtbox_SP_Ymax.Text)
        End If

        frm.chart_SP_Primary.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_SP_Decomposition.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_SP_Primary.ChartAreas(0).AxisY.Maximum = Ymax
        frm.chart_SP_Decomposition.ChartAreas(0).AxisY.Maximum = Ymax





        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            SpursSheet.range("A1:A3").font.bold = True
            SpursSheet.Cells(1, 1) = "Spur Area"
            SpursSheet.Cells(2, 1) = "Spur Power"
            SpursSheet.Cells(3, 1) = "Spur Jitter"

            SpursSheet.range("C1:C3").font.bold = True
            SpursSheet.Cells(1, 3) = "n/a"
            SpursSheet.Cells(2, 3) = "dBc"
            SpursSheet.Cells(3, 3) = "fs"

            SpursSheet.Cells(1, 2) = SpurArea
            SpursSheet.Cells(2, 2) = SpurPower
            SpursSheet.Cells(3, 2) = SpurJitter

            If (Spurs.Fden > 1) Then
                SpursSheet.range("X1").font.bold = True
                SpursSheet.cells(1, 24) = "MASH Sequence"
                For i = 0 To Spurs.SequenceLength - 1
                    SpursSheet.cells(2 + i, 24) = Spurs.Sequence(i)
                Next
            End If



        End If


        '   Show Legends
        If ShowLegend_Fpd Then
            frm.chart_SP_Primary.Series("Phase Detector").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Phase Detector").IsVisibleInLegend = False
        End If

        If ShowLegend1_FvcoModFosc Then
            frm.chart_SP_Primary.Series("Fvco%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fvco%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFosc Then
            frm.chart_SP_Decomposition.Series("Fvco%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend1_FvcoModFpd Then
            frm.chart_SP_Primary.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFpd Then
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend1_FoutModFosc Then
            frm.chart_SP_Primary.Series("Fout%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Fout%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend2_FoutModFosc Then
            frm.chart_SP_Decomposition.Series("Fout%Fosc").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fout%Fosc").IsVisibleInLegend = False
        End If

        If ShowLegend_IBS Then
            frm.chart_SP_Primary.Series("Integer Boundary").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Integer Boundary").IsVisibleInLegend = False
        End If

        If ShowLegend_PrimFrac Then
            frm.chart_SP_Primary.Series("Primary Fractional").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Primary Fractional").IsVisibleInLegend = False
        End If

        If ShowLegend_SubFrac Then
            frm.chart_SP_Primary.Series("Sub Fractional").IsVisibleInLegend = True
        Else
            frm.chart_SP_Primary.Series("Sub Fractional").IsVisibleInLegend = False
        End If

        If ShowLegend_MASH_Linear Then
            frm.chart_SP_Decomposition.Series("MASH_Linear").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_Linear").IsVisibleInLegend = False
        End If

        If ShowLegend_MASH_Nonlinear Then
            frm.chart_SP_Decomposition.Series("MASH_NonLinear").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_NonLinear").IsVisibleInLegend = False
        End If

        If ShowLegend2_FvcoModFpd Then
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("Fvco%Fpd").IsVisibleInLegend = False
        End If

        If ShowLegend_SpurShaping Then
            frm.chart_SP_Decomposition.Series("MASH_SpurShaping").IsVisibleInLegend = True
        Else
            frm.chart_SP_Decomposition.Series("MASH_SpurShaping").IsVisibleInLegend = False
        End If

        If bCancel Then
            MsgBox("Spur simulating exiting early because fraction is too large and does not simplify. Either increase timeout count, decrease max spur offset, or simplify fraction to simulate.")
            frm.txtbox_Status_Simulation.Text = "Spur Simulation executed due to timeout."
        End If
    End Sub
    Function ScoreSeed(Filter As LoopFilter, Spurs As FractionalSpurInfo, iSpur1 As Long, iSpur2 As Long, iSpur3 As Long, Mode As Integer) As Double
        Dim Offset As Double
        Dim Rolloff As Double
        Dim i As Integer, Fden As Long, Fnum As Long
        Dim SpurPower As Double, OffsetPower As Double
        Dim N As Long, L As Long, T1 As Double, T2 As Double, K As Double, Beta As Double
        Dim a As Double, b As Double

        Dim Spur As Double, OffsetFound As Boolean


        Dim QuitTimer As Long, bCancel As Boolean

        QuitTimer = TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour
        bCancel = False

        If (0 = Spurs.SequenceType) Then
            Call MakeSequence_Old(Spurs, bCancel, QuitTimer, 60)
        Else
            Call MakeSequence(Spurs, bCancel, QuitTimer, 60)
        End If

        SpurPower = 0
        OffsetPower = 0
        L = Spurs.SequenceLength
        Fden = Spurs.Fden
        Fnum = Spurs.Fnum

        For N = 1 To L
            a = 0
            b = 0

            T1 = 0
            T2 = 0

            K = Math.PI * N

            For i = 0 To L - 1

                T1 = T2
                If Spurs.FeedbackDivide > 0.1 Then
                    T2 = T1 + (Spurs.FeedbackDivide * 1.0# + Spurs.Sequence(i) * 1.0# / Fden) / (Spurs.FeedbackDivide * 1.0# + Fnum * 1.0# / Fden)
                Else
                    T2 = T1 + 1
                End If

                a = a + Spurs.Sequence(i) * (Math.Sin(2 * K * T2 / L) - Math.Sin(2 * K * T1 / L))
                b = b - Spurs.Sequence(i) * (Math.Cos(2 * K * T2 / L) - Math.Cos(2 * K * T1 / L))

            Next i

            Beta = (a ^ 2 + b ^ 2) / K ^ 2 'ignore output divide.  Doesn't impact optimization

            Spurs.Spur(N) = Beta / 4



        Next N


        '   Add up all the power from the spurs
        For i = 1 To Spurs.SequenceLength

            Offset = Filter.Fpd / Spurs.SequenceLength * i
            Rolloff = (ClosedLoopGain(Offset * 2 * Math.PI, Filter) / Filter.N) ^ 2
            Spur = Spurs.Spur(i) * Rolloff
            SpurPower = SpurPower + Spur

            If (i = iSpur1) Or (i = iSpur2) Or (i = iSpur3) Then
                OffsetPower = OffsetPower + Spur
                OffsetFound = True
            End If
        Next i

        If (3 = Mode) Then
            ScoreSeed = -OffsetPower
        ElseIf (2 = Mode) Then
            ScoreSeed = OffsetPower
        Else
            ScoreSeed = SpurPower
        End If

        Return ScoreSeed
    End Function



    Public Sub GenerateFractionalSpurs(ByRef frm As TIPLLatinumForm, ByRef Spurs As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        '  Fix the Denominator
        If Spurs.Fden < 1 Then
            Spurs.Fden = 1
            Spurs.Fnum = 0
        End If

        If (0 = frm.cmb_SP_MASH_Sequence.SelectedIndex) Then
            Call MakeSequence_Old(Spurs, bCancel, QuitTimer, MaxTimeout)
        Else
            Call MakeSequence(Spurs, bCancel, QuitTimer, MaxTimeout)
        End If

        Call AnalyzeSequence(frm, Spurs, bCancel, QuitTimer, MaxTimeout)
    End Sub
    Private Sub MakeSequence_Old(ByRef SpurInfo As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        Dim Order As Integer, Fnum As Long, Fden As Long, Acc(10) As Long, y(10, 9) As Long, Q(10) As Long
        Dim i As Long, j As Long, k As Long, SumOutput As Double, FilteredY(10) As Double, SubFractionalDivisor As Long
        Dim Coefficient As Long

        Order = SpurInfo.Order
        Fnum = SpurInfo.Fnum
        Fden = SpurInfo.Fden

        SubFractionalDivisor = 1
        If Order > 1 And Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        If Order > 2 And Fden Mod 3 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 3
        End If

        If Order > 3 And Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        SpurInfo.SequenceLength = SubFractionalDivisor * Fden

        '   Bail out if Sequence is too long
        If SpurInfo.SequenceLength + 9 > 64000 Then
            MsgBox("Sequence exceeding max length of 64000- exiting")
            Exit Sub
        End If

        '   Initialize the Modulator and Modulator Check
        For i = 0 To 10
            Acc(i) = 0
            Q(i) = 0
            For j = 0 To 9
                y(i, j) = 0
            Next j
        Next i

        If SpurInfo.Seed0 > 0 Then
            Acc(1) = Fden - SpurInfo.Seed0
        End If

        Acc(2) = SpurInfo.Seed1
        Q(0) = Fnum

        '   Run the Modulator
        For i = 0 To SpurInfo.SequenceLength + 9
            '   Add Up all the Orders
            For j = 1 To Order
                If j = 1 Then
                    '   1st Order Modulator
                    Call Modulator(Fden, Fnum, Acc(1), y(1, 0), Q(1))
                    FilteredY(1) = y(1, 0)
                ElseIf j = 2 Then
                    '   2nd Order Modulator
                    If i > 1 Then y(2, 1) = y(2, 0)
                    Call Modulator(Fden, -Q(1), Acc(2), y(2, 0), Q(2))
                    FilteredY(j) = y(2, 0) - y(2, 1)
                Else
                    '   Higher Order Modulators

                    '   Update Previous Outputs
                    For k = j - 1 To 1 Step -1
                        If i > k Then y(j, k) = y(j, k - 1)
                    Next

                    '   Run the Modulator Stage
                    Call Modulator(Fden, -Q(j - 1), Acc(j), y(j, 0), Q(j))

                    '   Apply the Output Filter
                    FilteredY(j) = y(j, 0)
                    Coefficient = 1
                    For k = 1 To j - 1
                        Coefficient = -Coefficient * (j - k) / k
                        FilteredY(j) = FilteredY(j) + Coefficient * y(j, k)
                    Next k
                End If

            Next j

            '   Add Up All the outputs for the final result
            SumOutput = 0
            For j = 1 To Order
                SumOutput = SumOutput + FilteredY(j)
            Next j
            If (i >= 10) Then
                SpurInfo.Sequence(i - 10) = SumOutput / Fden
            End If

            '   Bail out if timeout exceeded
            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If

        Next i
        '  Now copy the quantizer output to the output
    End Sub

    Private Sub MakeSequence(ByRef SpurInfo As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        Dim Order As Integer, Fnum As Long, Fden As Long
        Dim i As Long, SubFractionalDivisor As Long

        Dim Acc1 As Long, Acc2 As Long, Acc3 As Long, Acc4 As Long
        Dim Acc1_Old As Long, Acc2_Old As Long, Acc3_Old As Long, Acc4_Old As Long
        Dim Y1 As Long, Y2 As Long, Y3 As Long, Y4 As Long
        Dim Y2_Old As Long, Y3_Old As Long, Y4_Old As Long, Y3_Old_Old As Long, Y4_Old_Old As Long, Y4_Old_Old_Old As Long
        Dim S1 As Long, S2 As Long, S3 As Long, S4 As Long

        Order = SpurInfo.Order
        Fnum = SpurInfo.Fnum
        Fden = SpurInfo.Fden

        SubFractionalDivisor = 1
        If Order > 1 And Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        If Order > 2 And Fden Mod 3 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 3
        End If

        If Order > 3 And Fden Mod 2 = 0 Then
            SubFractionalDivisor = SubFractionalDivisor * 2
        End If

        SpurInfo.SequenceLength = SubFractionalDivisor * Fden

        '   Run the Modulator
        For i = 0 To SpurInfo.SequenceLength + 9

            If (0 = i) Then
                Acc1 = SpurInfo.Seed0
                Acc2 = 0
                Acc3 = 0
                Acc4 = 0

                Acc1_Old = 0
                Acc2_Old = 0
                Acc3_Old = 0
                Acc4_Old = 0

                Y1 = 0
                Y2 = 0
                Y2_Old = 0
                Y3 = 0
                Y3_Old = 0
                Y3_Old_Old = 0
                Y4 = 0
                Y4_Old = 0
                Y4_Old_Old = 0
                Y4_Old_Old_Old = 0

                S1 = 0
                S2 = 0
                S3 = 0
                S1 = 0

            Else
                Acc1 = (Acc1_Old + Fnum) Mod Fden
                Acc2 = (Acc2_Old + Acc1_Old) Mod Fden
                Acc3 = (Acc3_Old + Acc2_Old) Mod Fden
                Acc4 = (Acc4_Old + Acc3_Old) Mod Fden

                Y1 = Math.Floor((Acc1_Old + Fnum) / Fden)
                Y2 = Math.Floor((Acc2_Old + Acc1_Old) / Fden)
                Y3 = Math.Floor((Acc3_Old + Acc2_Old) / Fden)
                Y4 = Math.Floor((Acc4_Old + Acc3_Old) / Fden)

                S1 = Y1
                S2 = S1 + Y2 - Y2_Old
                S3 = S2 + Y3 - 2 * Y3_Old + Y3_Old_Old
                S4 = S3 + Y4 - 3 * Y4_Old + 3 * Y4_Old_Old - Y4_Old_Old_Old
            End If


            '   Log Old Values
            Acc1_Old = Acc1
            Acc2_Old = Acc2
            Acc3_Old = Acc3
            Acc4_Old = Acc4

            Y2_Old = Y2

            Y3_Old_Old = Y3_Old
            Y3_Old = Y3

            Y4_Old_Old_Old = Y4_Old_Old
            Y4_Old_Old = Y4_Old
            Y4_Old = Y4

            '   Record all but the first 10
            If (i >= 10) Then
                If (1 = Order) Then
                    SpurInfo.Sequence(i - 10) = S1
                ElseIf (2 = Order) Then
                    SpurInfo.Sequence(i - 10) = S2
                ElseIf (3 = Order) Then
                    SpurInfo.Sequence(i - 10) = S3
                Else
                    SpurInfo.Sequence(i - 10) = S4
                End If

            End If

            '   Bail out if Sequence is too long
            If i > 64000 Then
                MsgBox("Sequence exceeding max length of 64000- exiting")
                Exit Sub
            End If

            '   Bail out if timeout exceeded
            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If

        Next i


    End Sub
    Private Sub GenerateDitheredFractionalSpurs(ByRef frm As TIPLLatinumForm, ByRef Spurs As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        Dim L As Long
        Dim N As Long, i As Long, Fnum As Long, Fden As Long
        Dim a As Double, b As Double, Beta As Double
        Dim T1 As Double, T2 As Double
        Dim Y1 As Long, Acc1 As Long, Acc1_Old As Long
        Dim SubFractionalDivisor As Integer, SpurShaping As Double, K As Double

        '   Create Sequence
        Acc1_Old = 0
        Fnum = Spurs.Fnum
        Fden = Spurs.Fden
        SubFractionalDivisor = Spurs.SequenceLength / Fden

        If Fden > 64000 Then
            MsgBox("Sequence exceeding max length of 64000- exiting")
            Exit Sub
        End If
        '   Run 1st Order Modulator
        For i = 0 To Fden + 9

            If (0 = i) Then
                Y1 = 0
            Else
                Acc1 = (Acc1_Old + Fnum) Mod Fden
                Y1 = Math.Floor((Acc1_Old + Fnum) / Fden)
            End If

            '   Log Old Values
            Acc1_Old = Acc1

            '   Bail out if timeout exceeded
            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If

            If (i > 9) Then
                Spurs.Sequence(i - 10) = Y1
            End If
        Next i

        L = Fden


        For N = 1 To Spurs.DisplaySequenceLength
            a = 0
            b = 0

            T1 = 0
            T2 = 0

            K = Math.PI * N

            For i = 0 To L - 1

                T1 = T2
                If Spurs.FeedbackDivide > 0.1 Then
                    T2 = T1 + (Spurs.FeedbackDivide * 1.0# + Spurs.Sequence(i) * 1.0# / Fden) / (Spurs.FeedbackDivide * 1.0# + Fnum * 1.0# / Fden)
                Else
                    T2 = T1 + 1
                End If

                a = a + Spurs.Sequence(i) * (Math.Sin(2 * K * T2 / L) - Math.Sin(2 * K * T1 / L))
                b = b - Spurs.Sequence(i) * (Math.Cos(2 * K * T2 / L) - Math.Cos(2 * K * T1 / L))

            Next i

            Beta = (a ^ 2 + b ^ 2) * (L / K) ^ 2 / Spurs.OutputDivide ^ 2

            '   Add Spur Shaping
            If (Spurs.Order < 2) Then
                SpurShaping = 1
            ElseIf (Spurs.SequenceType = 1) Then
                SpurShaping = (2 * Math.PI) ^ 2 * (2 * Math.Sin(K / L)) ^ (2 * (2 - 1)) / 12
            Else
                SpurShaping = (2 * Math.PI) ^ 2 * (2 * Math.Sin(K / L)) ^ (2 * (Spurs.Order - 1)) / 12

            End If


            Spurs.Spur(N) = SpurShaping * Beta / 4

            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If

        Next N




    End Sub
    Private Sub AnalyzeSequence(ByRef frm As TIPLLatinumForm, ByRef Spurs As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        Dim L As Long
        Dim N As Long, i As Long, Fnum As Long, Fden As Long, K As Double
        Dim a As Double, b As Double
        Dim T1 As Double, T2 As Double
        Dim DisplayModulo As Long

        L = Spurs.SequenceLength
        Fden = Spurs.Fden
        Fnum = Spurs.Fnum

        If (Spurs.DisplaySequenceLength) > 1000 Then
            DisplayModulo = (Spurs.DisplaySequenceLength) / 1000
        Else
            DisplayModulo = 1
        End If

        For N = 1 To Spurs.DisplaySequenceLength
            a = 0
            b = 0

            T1 = 0
            T2 = 0

            K = Math.PI * N

            For i = 0 To L - 1

                T1 = T2
                If Spurs.FeedbackDivide > 0.1 Then
                    T2 = T1 + (Spurs.FeedbackDivide * 1.0# + Spurs.Sequence(i) * 1.0# / Fden) / (Spurs.FeedbackDivide * 1.0# + Fnum * 1.0# / Fden)
                Else
                    T2 = T1 + 1
                End If

                a = a + Spurs.Sequence(i) * (Math.Sin(2 * K * T2 / L) - Math.Sin(2 * K * T1 / L))
                b = b - Spurs.Sequence(i) * (Math.Cos(2 * K * T2 / L) - Math.Cos(2 * K * T1 / L))

                'a = a + Spurs.Sequence(i) * (Math.Sin(K * T2 / L) - Math.Sin(K * T1 / L))
                'b = b - Spurs.Sequence(i) * (Math.Cos(K * T2 / L) - Math.Cos(K * T1 / L))

            Next i


            'Spurs.Spur(N) = (a ^ 2 + b ^ 2) * (L / K) ^ 2 / Spurs.OutputDivide ^ 2 / 4 / N
            Spurs.Spur(N) = (a ^ 2 + b ^ 2) * (L / K) ^ 2 / Spurs.OutputDivide ^ 2 / N ^ 2 / 4

            ' If N > 1 Then
            '  Spurs.Spur(N) = Spurs.Spur(N) * (2 * Math.PI) ^ 2 / (Math.Sin(N * Math.PI / L)) ^ 2
            'End If

            'Spurs.Spur(N) = Spurs.Spur(N) / (Math.Sin(K / L)) ^ 2

            If N Mod DisplayModulo = 0 Then
                frm.txtbox_Status_Simulation.Text = "Calculating Spurs " + (N * 100.0 / Spurs.DisplaySequenceLength).ToString("###.#") + "%"
                frm.txtbox_Status_Simulation.Update()
            End If


            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If

        Next N
    End Sub
    Private Sub AnalyzeSequence_Old(ByRef frm As TIPLLatinumForm, ByRef Spurs As FractionalSpurInfo, bCancel As Boolean, QuitTimer As Long, MaxTimeout As Long)
        Dim Sequence(64000) As Integer, L As Long
        Dim N As Long, i As Long, Fnum As Long, Fden As Long
        Dim a(40000) As Double, b(40000) As Double, Beta As Double
        Dim T1 As Double, T2 As Double
        Dim DisplayModulo As Long

        L = Spurs.SequenceLength

        Fden = Spurs.Fden
        Fnum = Spurs.Fnum

        If (Spurs.DisplaySequenceLength) > 1000 Then
            DisplayModulo = (Spurs.DisplaySequenceLength) / 1000
        Else
            DisplayModulo = 1
        End If

        'Full Model Spur Calculations
        ReDim a(Spurs.DisplaySequenceLength)
        ReDim b(Spurs.DisplaySequenceLength)

        For N = 1 To Spurs.DisplaySequenceLength
            a(N) = 0
            b(N) = 0

            T1 = 0
            T2 = 0

            For i = 0 To L - 1
                T1 = T2
                If Spurs.FeedbackDivide > 0.1 Then
                    T2 = T1 + (Spurs.FeedbackDivide + Sequence(i)) * 1.0# / (Spurs.FeedbackDivide * 1.0# + Fnum * 1.0# / Fden)
                Else
                    T2 = T1 + 1
                End If

                a(N) = a(N) + Spurs.Sequence(i) * (Math.Sin(2 * N * T2 * Math.PI / L) - Math.Sin(2 * N * T1 * Math.PI / L))
                b(N) = b(N) - Spurs.Sequence(i) * (Math.Cos(2 * N * T2 * Math.PI / L) - Math.Cos(2 * N * T1 * Math.PI / L))
            Next i

            a(N) = a(N) / (N * Math.PI)
            b(N) = b(N) / (N * Math.PI)

            If Math.Abs(a(N)) < 0.0000000001 Then a(N) = 0
            If Math.Abs(b(N)) < 0.0000000001 Then b(N) = 0

            Beta = L * Math.Sqrt(a(N) ^ 2 + b(N) ^ 2) / N

            '   Now Apply Dithering
            '    If (Spurs.Dither > 0.01) And (N Mod (L / Spurs.Fden) > 0) Then
            ' Beta = Beta * (1 - Spurs.Dither)
            ' End If

            '   Now Divide Spur by Output Divide
            Beta = Beta / Spurs.OutputDivide
            Spurs.Spur(N) = Beta ^ 2 / 4

            If N Mod DisplayModulo = 0 Then
                frm.txtbox_Status_Simulation.Text = "Calculating Spurs " + (N * 100.0 / Spurs.DisplaySequenceLength).ToString("###.#") + "%"
                frm.txtbox_Status_Simulation.Update()
            End If


            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit For
            End If
        Next N
    End Sub
    Sub Modulator(ByRef Fden As Long, ByRef x As Long, ByRef Acc As Long, ByRef y As Long, ByRef Q As Long)
        Acc = Acc + x - y
        If Acc >= Fden Then
            y = Fden
        Else
            y = 0
        End If
        Q = y - Acc
    End Sub

    Function GCD(ByVal x As Long, ByVal y As Long) As Long

        If (y < x) Then
            GCD = y
        Else
            GCD = x
            x = y
        End If

        If GCD < 2 Then
            GCD = 1
            Exit Function
        End If

        While (x > GCD)
            x = x - GCD
            If (x < GCD) Then
                y = x
                x = GCD
                GCD = y
            End If
        End While

    End Function

    Function FixPLLFraction(Order As Integer, ByRef Dither As Double, ByRef Fnum As Long, ByRef Fden As Long, ByRef Seed0 As Long, ByRef Seed1 As Long) As Boolean
        Dim Factor As Long, SequenceLength As Long, MaxSequenceLength As Long = 64000, OldFnum As Long, OldFden As Long

        '   This function looks at the PLL fraction.  If it is too large, it simplifies it to something that can be simulated and returns true
        OldFden = Fden
        OldFnum = Fnum
        FixPLLFraction = False

        If (Fden = 0) Then
            Fnum = 0
            Fden = 1
            Exit Function
        End If

        If Seed0 > Fden - 1 Then Seed0 = Fden - 1
        If Seed1 > Fden - 1 Then Seed1 = Fden - 1

        If (Fnum = 0) Then
            If (Seed0 = 0) And (Seed1 = 0) Then
                Fden = 1
            Else
                Factor = Fden
                If Seed0 > 0 Then
                    Factor = GCD(Factor, Seed0)
                End If
                If (Seed1 > 0) Then
                    Factor = GCD(Factor, Seed1)
                End If
                Fden = Fden / Factor
                Seed0 = Seed0 / Factor
                Seed1 = Seed1 / Factor
            End If
            Exit Function
        End If

        Factor = GCD(Fnum, Fden)

        If (Seed0 > 0) Then
            Factor = GCD(Factor, Seed0)
        End If
        If (Seed1 > 0) Then
            Factor = GCD(Factor, Seed1)
        End If

        Fnum = Fnum / Factor
        Fden = Fden / Factor
        Seed0 = Seed0 / Factor
        Seed1 = Seed1 / Factor



        '   Now Figure out sequence length 
        SequenceLength = Fden
        If (Order > 1) And (Fden Mod 2 = 0) Then
            SequenceLength = SequenceLength * 2
        End If

        If (Order > 2) And (Fden Mod 3 = 0) Then
            SequenceLength = SequenceLength * 3
        End If

        If (Order > 3) And (Fden Mod 2 = 0) Then
            SequenceLength = SequenceLength * 2
        End If

        '   Change the fraction if sequence length is too long
        If SequenceLength > MaxSequenceLength Then
            FixPLLFraction = True

            '   Set up Dithering 
            If Fden > 10000000.0 Then
                Dither = 1
            ElseIf Fden > 1000000.0 Then
                Dither = Dither + 0.75
            ElseIf Fden > 100000.0 Then
                Dither = Dither + 0.25
            End If
            If Dither > 1 Then Dither = 1

            '   Try Setting Denominator to 60000 see if fraction reduces

            Fden = 60000
            Fnum = OldFnum * (60000 / OldFden)
            Factor = GCD(Fnum, Fden)

            '   If it doesn't reduce, round off Numerator to nearest 10 and try again
            If (Factor = 1) Then
                If (Fnum Mod 10) > 5 Then
                    Fnum = Fnum + 10 - (Fnum Mod 10)
                Else
                    Fnum = Fnum - (Fnum Mod 10)
                End If
                Factor = GCD(Fnum, Fden)
            End If

            Fnum = Fnum / Factor
            Fden = Fden / Factor

            '   Now Recalculate the sequence length
            SequenceLength = Fden
            If (Order > 1) And (Fden Mod 2 = 0) Then
                SequenceLength = SequenceLength * 2
            End If

            If (Order > 2) And (Fden Mod 3 = 0) Then
                SequenceLength = SequenceLength * 3
            End If

            If (Order > 3) And (Fden Mod 2 = 0) Then
                SequenceLength = SequenceLength * 2
            End If

            '   If This Still Fails just force a fractional denominator that we know won't exceed max length of 64000
            If (SequenceLength > MaxSequenceLength) Then
                If (Order < 2) Then
                    Fden = 60000
                ElseIf (Order < 3) Then
                    Fden = 30000
                ElseIf (Order < 4) Then
                    Fden = 10000
                Else
                    Fden = 5000
                End If

                Fnum = OldFnum * Fden / OldFden
                Factor = GCD(Fnum, Fden)
                Fnum = Fnum / Factor
                Fden = Fden / Factor
            End If
        End If
    End Function


End Module
