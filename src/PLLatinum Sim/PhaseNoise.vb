' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module PhaseNoise

    Public Structure ImportedNoiseData
        Public Frequency As Double
        Public NumPoints As Long
        Public Fmin As Double
        Public Fmax As Double
        Public Value() As Single
    End Structure

    Public Structure PhaseNoiseMetrics
        Public Fvco As Double
        Public Fpd As Double
        Public Fosc As Double
        Public Divide As Double
        Public VCOMult As Double
        Public Dither As Double
        Public Order As Integer

        Public NumPoints As Integer
        Public Fmin As Double
        Public Fmax As Double

        Public Offset() As Double
        Public OffsetNoise() As Double

        Public IntLimitLow As Double
        Public IntLimitHigh As Double

        Public OSC_EN As Integer
        Public OSC_F3 As Double
        Public OSC_F2 As Double
        Public OSC_Floor As Double
        Public OSC_FilePath As String

        Public VCO_EN As Integer
        Public VCO_F3 As Double
        Public VCO_F2 As Double
        Public VCO_FLR As Double
        Public VCO_FilePath As String

        Public PLL_EN As Integer
        Public PLL_FOM As Double
        Public PLL_Flicker As Double
        Public PLL_Frac As Double
        Public PLL_FilePath As String

        Public OUT_EN As Integer
        Public OUT_FLK As Double
        Public OUT_FLR As Double
        Public OUT_DivMult_FLR As Double

        Public FILT_EN As Integer

        Public AMP_EN As Integer
        Public AMP_NV As Double
        Public AMP_NA As Double
        Public AMP_R As Double
        Public AMP_C As Double

        Public Area As Double
    End Structure

    Public Function GetPhaseNoiseMetrics(ByRef frm As TIPLLatinumForm) As PhaseNoiseMetrics

        ReDim GetPhaseNoiseMetrics.Offset(6)

        'Get all the Phase Noise Metrics and form that them.
        GetPhaseNoiseMetrics.Fvco = Convert.ToDouble(frm.txtbox_Diagram_Fvco.Text) * 1000000.0#
        GetPhaseNoiseMetrics.Fpd = Convert.ToDouble(frm.txtbox_Diagram_Fpd.Text) * 1000000.0#
        GetPhaseNoiseMetrics.Fosc = Convert.ToDouble(frm.txtbox_Diagram_Fosc.Text) * 1000000.0#

        If frm.txtbox_Diagram_Fosc.Visible Then
            GetPhaseNoiseMetrics.Fosc = Convert.ToDouble(frm.txtbox_Diagram_Fosc.Text) * 1000000.0#
        Else
            GetPhaseNoiseMetrics.Fosc = Convert.ToDouble(frm.txtbox_Diagram_Fvco.Text) * 1000000.0#
        End If



        GetPhaseNoiseMetrics.VCOMult = Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
        If GetPhaseNoiseMetrics.VCOMult < 0.1 Then GetPhaseNoiseMetrics.VCOMult = 1
        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") Then
            GetPhaseNoiseMetrics.Divide = 1.0 / Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        Else
            GetPhaseNoiseMetrics.Divide = Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        End If

        If frm.txtbox_Diagram_LoopDiv.Visible Then
            If (frm.txtbox_Diagram_LoopDiv_DivOrMultSign.Text = "x") Then
                GetPhaseNoiseMetrics.Divide = GetPhaseNoiseMetrics.Divide / Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
            Else
                GetPhaseNoiseMetrics.Divide = GetPhaseNoiseMetrics.Divide * Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
            End If
        End If

        GetPhaseNoiseMetrics.Dither = Convert.ToDouble(frm.txtbox_Diagram_Randomization.Text) / 100.0#
        GetPhaseNoiseMetrics.Order = Convert.ToDouble(frm.cmb_Diagram_FractionalOrder.Text)

        GetPhaseNoiseMetrics.IntLimitLow = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Lower.Text) * 1000
        GetPhaseNoiseMetrics.IntLimitHigh = Convert.ToDouble(frm.txtbox_PN_IntegrationLimit_Upper.Text) * 1000000.0

        GetPhaseNoiseMetrics.NumPoints = Convert.ToInt32(frm.txtbox_PN_Points.Text)

        GetPhaseNoiseMetrics.Fmin = Convert.ToDouble(frm.txtbox_PN_Xmin.Text) * 1000000.0#
        GetPhaseNoiseMetrics.Fmax = Convert.ToDouble(frm.txtbox_PN_Xmax.Text) * 1000000.0#

        GetPhaseNoiseMetrics.Offset(0) = Convert.ToDouble(frm.txtbox_PN_Offset1.Text) * 1000
        GetPhaseNoiseMetrics.Offset(1) = Convert.ToDouble(frm.txtbox_PN_Offset2.Text) * 1000
        GetPhaseNoiseMetrics.Offset(2) = Convert.ToDouble(frm.txtbox_PN_Offset3.Text) * 1000
        GetPhaseNoiseMetrics.Offset(3) = Convert.ToDouble(frm.txtbox_PN_Offset4.Text) * 1000
        GetPhaseNoiseMetrics.Offset(4) = Convert.ToDouble(frm.txtbox_PN_Offset5.Text) * 1000
        GetPhaseNoiseMetrics.Offset(5) = Convert.ToDouble(frm.txtbox_PN_Offset6.Text) * 1000

        GetPhaseNoiseMetrics.OSC_F3 = Convert.ToDouble(frm.txtbox_PN_OSC_F3.Text)
        GetPhaseNoiseMetrics.OSC_F2 = Convert.ToDouble(frm.txtbox_PN_OSC_F2.Text)
        GetPhaseNoiseMetrics.OSC_Floor = Convert.ToDouble(frm.txtbox_PN_OSC_FLR.Text)

        GetPhaseNoiseMetrics.PLL_FOM = Convert.ToDouble(frm.txtbox_PN_PLL_FOM.Text)
        GetPhaseNoiseMetrics.PLL_Flicker = Convert.ToDouble(frm.txtbox_PN_PLL_FLK.Text)
        GetPhaseNoiseMetrics.PLL_Frac = Convert.ToDouble(frm.txtbox_PN_PLL_FRAC.Text)
        GetPhaseNoiseMetrics.PLL_FilePath = Application.StartupPath & "\PLLnoise.txt"

        GetPhaseNoiseMetrics.VCO_F3 = Convert.ToDouble(frm.txtbox_PN_VCO_F3.Text)
        GetPhaseNoiseMetrics.VCO_F2 = Convert.ToDouble(frm.txtbox_PN_VCO_F2.Text)
        GetPhaseNoiseMetrics.VCO_FLR = Convert.ToDouble(frm.txtbox_PN_VCO_FLR.Text)
        GetPhaseNoiseMetrics.VCO_FilePath = Application.StartupPath & "\VCOnoise.txt"

        If frm.chkbox_PN_DistPath_EN.Checked Then
            GetPhaseNoiseMetrics.OUT_FLK = Convert.ToDouble(frm.txtbox_PN_OUT_FLK.Text)
            GetPhaseNoiseMetrics.OUT_FLR = Convert.ToDouble(frm.txtbox_PN_OUT_FLR.Text)
            GetPhaseNoiseMetrics.OUT_DivMult_FLR = Convert.ToDouble(frm.txtbox_PN_OUT_DivMult_FLR.Text)

            If (GetPhaseNoiseMetrics.OUT_FLR < -200) And (GetPhaseNoiseMetrics.OUT_FLK < -200) And (GetPhaseNoiseMetrics.OUT_DivMult_FLR < -200) Then
                GetPhaseNoiseMetrics.OUT_FLR = -200
                frm.txtbox_PN_OUT_FLR.Text = -200
            End If

        Else
            GetPhaseNoiseMetrics.OUT_FLK = -1000
            GetPhaseNoiseMetrics.OUT_FLR = -1000
            GetPhaseNoiseMetrics.OUT_DivMult_FLR = -1000
        End If

        GetPhaseNoiseMetrics.AMP_NV = (Convert.ToDouble(frm.txtbox_PN_AMP_NV.Text) * 0.000000001)
        GetPhaseNoiseMetrics.AMP_NA = (Convert.ToDouble(frm.txtbox_PN_AMP_NC.Text) * 0.000000000001)
        GetPhaseNoiseMetrics.AMP_R = (Convert.ToDouble(frm.txtbox_PN_AMP_Resist.Text) * 1000)
        GetPhaseNoiseMetrics.AMP_C = (Convert.ToDouble(frm.txtbox_PN_AMP_Cap.Text) * 0.000001)

        If frm.chkbox_PN_AMP_EN.Checked Then
            GetPhaseNoiseMetrics.AMP_EN = 1
        Else
            GetPhaseNoiseMetrics.AMP_EN = 0
        End If

        Return GetPhaseNoiseMetrics
    End Function



End Module
