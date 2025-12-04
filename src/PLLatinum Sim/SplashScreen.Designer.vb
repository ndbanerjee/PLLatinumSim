' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

<Global.Microsoft.VisualBasic.CompilerServices.DesignerGenerated()>
Partial Class SplashScreen
    Inherits System.Windows.Forms.Form

    'Form overrides dispose to clean up the component list.
    <System.Diagnostics.DebuggerNonUserCode()>
    Protected Overrides Sub Dispose(ByVal disposing As Boolean)
        Try
            If disposing AndAlso components IsNot Nothing Then
                components.Dispose()
            End If
        Finally
            MyBase.Dispose(disposing)
        End Try
    End Sub
    Friend WithEvents ApplicationTitle As System.Windows.Forms.Label
    Friend WithEvents Version As System.Windows.Forms.Label
    Friend WithEvents Copyright As System.Windows.Forms.Label

    'Required by the Windows Form Designer
    Private components As System.ComponentModel.IContainer

    'NOTE: The following procedure is required by the Windows Form Designer
    'It can be modified using the Windows Form Designer.  
    'Do not modify it using the code editor.
    <System.Diagnostics.DebuggerStepThrough()>
    Private Sub InitializeComponent()
        Me.Version = New System.Windows.Forms.Label()
        Me.Copyright = New System.Windows.Forms.Label()
        Me.ApplicationTitle = New System.Windows.Forms.Label()
        Me.picture_SplashScreen_TILogo = New System.Windows.Forms.PictureBox()
        Me.txtbox_SplashScreenStatus = New System.Windows.Forms.TextBox()
        CType(Me.picture_SplashScreen_TILogo, System.ComponentModel.ISupportInitialize).BeginInit()
        Me.SuspendLayout()
        '
        'Version
        '
        Me.Version.Anchor = System.Windows.Forms.AnchorStyles.None
        Me.Version.BackColor = System.Drawing.Color.Transparent
        Me.Version.Font = New System.Drawing.Font("Arial", 12.0!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.Version.ForeColor = System.Drawing.Color.White
        Me.Version.Location = New System.Drawing.Point(246, 220)
        Me.Version.Name = "Version"
        Me.Version.Size = New System.Drawing.Size(214, 20)
        Me.Version.TabIndex = 1
        Me.Version.Text = "Version {0}.{1:0}"
        '
        'Copyright
        '
        Me.Copyright.Anchor = System.Windows.Forms.AnchorStyles.None
        Me.Copyright.BackColor = System.Drawing.Color.Black
        Me.Copyright.Font = New System.Drawing.Font("Arial", 12.0!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.Copyright.ForeColor = System.Drawing.Color.White
        Me.Copyright.Location = New System.Drawing.Point(246, 243)
        Me.Copyright.Name = "Copyright"
        Me.Copyright.Size = New System.Drawing.Size(285, 21)
        Me.Copyright.TabIndex = 2
        Me.Copyright.Text = "Copyright"
        '
        'ApplicationTitle
        '
        Me.ApplicationTitle.Anchor = System.Windows.Forms.AnchorStyles.None
        Me.ApplicationTitle.BackColor = System.Drawing.Color.Transparent
        Me.ApplicationTitle.Font = New System.Drawing.Font("Arial", 36.0!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.ApplicationTitle.ForeColor = System.Drawing.Color.White
        Me.ApplicationTitle.Location = New System.Drawing.Point(55, 35)
        Me.ApplicationTitle.Name = "ApplicationTitle"
        Me.ApplicationTitle.Size = New System.Drawing.Size(453, 54)
        Me.ApplicationTitle.TabIndex = 0
        Me.ApplicationTitle.Text = "Application Title"
        Me.ApplicationTitle.TextAlign = System.Drawing.ContentAlignment.MiddleCenter
        '
        'picture_SplashScreen_TILogo
        '
        Me.picture_SplashScreen_TILogo.BackColor = System.Drawing.Color.Red
        Me.picture_SplashScreen_TILogo.Image = Global.TIPLLatinumSim.My.Resources.Resources.TI_platform_bar_red
        Me.picture_SplashScreen_TILogo.Location = New System.Drawing.Point(-204, 153)
        Me.picture_SplashScreen_TILogo.Name = "picture_SplashScreen_TILogo"
        Me.picture_SplashScreen_TILogo.Size = New System.Drawing.Size(735, 62)
        Me.picture_SplashScreen_TILogo.TabIndex = 3
        Me.picture_SplashScreen_TILogo.TabStop = False
        '
        'txtbox_SplashScreenStatus
        '
        Me.txtbox_SplashScreenStatus.BackColor = System.Drawing.Color.Black
        Me.txtbox_SplashScreenStatus.BorderStyle = System.Windows.Forms.BorderStyle.None
        Me.txtbox_SplashScreenStatus.Font = New System.Drawing.Font("Arial", 12.0!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.txtbox_SplashScreenStatus.ForeColor = System.Drawing.Color.White
        Me.txtbox_SplashScreenStatus.Location = New System.Drawing.Point(12, 237)
        Me.txtbox_SplashScreenStatus.Name = "txtbox_SplashScreenStatus"
        Me.txtbox_SplashScreenStatus.Size = New System.Drawing.Size(237, 19)
        Me.txtbox_SplashScreenStatus.TabIndex = 4
        Me.txtbox_SplashScreenStatus.Text = "txtbox_SplashScreenStatus"
        '
        'SplashScreen
        '
        Me.AutoScaleDimensions = New System.Drawing.SizeF(6.0!, 13.0!)
        Me.AutoScaleMode = System.Windows.Forms.AutoScaleMode.Font
        Me.BackColor = System.Drawing.Color.Black
        Me.ClientSize = New System.Drawing.Size(558, 268)
        Me.ControlBox = False
        Me.Controls.Add(Me.txtbox_SplashScreenStatus)
        Me.Controls.Add(Me.picture_SplashScreen_TILogo)
        Me.Controls.Add(Me.Version)
        Me.Controls.Add(Me.Copyright)
        Me.Controls.Add(Me.ApplicationTitle)
        Me.FormBorderStyle = System.Windows.Forms.FormBorderStyle.FixedSingle
        Me.MaximizeBox = False
        Me.MinimizeBox = False
        Me.Name = "SplashScreen"
        Me.ShowInTaskbar = False
        Me.StartPosition = System.Windows.Forms.FormStartPosition.CenterScreen
        CType(Me.picture_SplashScreen_TILogo, System.ComponentModel.ISupportInitialize).EndInit()
        Me.ResumeLayout(False)
        Me.PerformLayout()

    End Sub
    Friend WithEvents picture_SplashScreen_TILogo As System.Windows.Forms.PictureBox
    Friend WithEvents txtbox_SplashScreenStatus As System.Windows.Forms.TextBox

End Class
