' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Public Class frmTICSProImport

    Private Sub btn_TICSPro_OK_Click(sender As Object, e As EventArgs) Handles btn_TICSPro_OK.Click
        TIPLLatinumForm.LoadTICSProFile()
        Me.Hide()
    End Sub

    Private Sub btn_TICSPro_Cancel_Click(sender As Object, e As EventArgs) Handles btn_TICSPro_Cancel.Click
        Me.Hide()
    End Sub
End Class