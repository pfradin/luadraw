-- luadraw_mol.lua
-- date 2026/12/06
-- version 3.8
-- Copyright 2026 Patrick Fradin
-- This work may be distributed and/or modified under the
-- conditions of the LaTeX Project Public License.
-- The latest version of this license is in
--   https://ctan.org

-- Elementary representation of molecules

local ld = luadraw
local pt3d = ld.pt3d
local vecI, vecJ, vecK, Origin = pt3d.vecI, pt3d.vecJ, pt3d.vecK, pt3d.Origin

-- Table CPK (couleurs xcolor et rayons relatifs par rapport au Carbone = 1.0)
ld.CPK = {
    -- Non-métaux courants
    H  = { color = "white",            scale = 0.60 },
    B  = { color = "pink!80!orange",   scale = 0.90 },
    C  = { color = "darkgray",         scale = 1.00 },
    N  = { color = "blue",             scale = 0.95 },
    O  = { color = "red",              scale = 0.92 },
    F  = { color = "green!70",         scale = 0.85 },
    Si = { color = "yellow!60!brown",  scale = 1.25 },
    P  = { color = "orange",           scale = 1.15 },
    S  = { color = "yellow!90!orange", scale = 1.20 },
    Cl = { color = "green",            scale = 1.15 },
    As = { color = "violet!80!brown",  scale = 1.25 },
    Se = { color = "orange!80!yellow", scale = 1.25 },
    Br = { color = "brown",            scale = 1.25 },
    I  = { color = "purple",           scale = 1.40 },

    -- Gaz nobles
    He = { color = "cyan!30",          scale = 0.70 },
    Ne = { color = "cyan!50",          scale = 0.85 },
    Ar = { color = "cyan!70",          scale = 1.10 },
    Kr = { color = "cyan!80!blue",     scale = 1.25 },
    Xe = { color = "cyan!60!blue",     scale = 1.40 },

    -- Alcalins et alcalino-terreux
    Li = { color = "violet!70",        scale = 1.25 },
    Na = { color = "violet",           scale = 1.35 },
    K  = { color = "violet!80!blue",   scale = 1.55 },
    Mg = { color = "green!60!black",   scale = 1.25 },
    Ca = { color = "green!70!gray",    scale = 1.45 },
    Ba = { color = "green!50!black",   scale = 1.60 },

    -- Métaux usuels et de transition
    Al = { color = "gray!70",          scale = 1.25 },
    Ti = { color = "gray!80",          scale = 1.30 },
    Cr = { color = "gray!60!blue",     scale = 1.25 },
    Mn = { color = "purple!70!gray",   scale = 1.25 },
    Fe = { color = "orange!70!black",  scale = 1.30 },
    Co = { color = "blue!70!pink",     scale = 1.25 },
    Ni = { color = "green!60!gray",    scale = 1.25 },
    Cu = { color = "brown!80!orange",  scale = 1.25 },
    Zn = { color = "gray!70!blue",     scale = 1.25 },
    Ag = { color = "lightgray",        scale = 1.35 },
    Au = { color = "yellow!80!brown",  scale = 1.35 },
    Hg = { color = "gray!60",          scale = 1.40 },
    Pb = { color = "darkgray!80!black",scale = 1.45 }
}

function ld.graph3d:newMol(R1, r1)
    local Mol = {}
    Mol.R, Mol.r = R1, r1
    Mol.objects = {}

    Mol.addAtom = function(list, color, r) -- color : symbole CPK ou couleur xcolor
        local cpk = ld.CPK[color]
        local col = cpk and cpk.color or color
        local rad = r or (cpk and (Mol.R * cpk.scale) or Mol.R)

        if pt3d.isPoint3d(list) then list = {list} end
        for _, A in ipairs(list) do
            table.insert(Mol.objects, {A, col, rad, true}) -- true = vrai atome
        end
    end

    local function findAtom(pt)
        for _, obj in ipairs(Mol.objects) do
            if obj[4] == true and pt3d.N1(pt - obj[1]) < 1e-6 then
                return obj[3], obj[2] -- renvoie radius, color
            end
        end
        return Mol.R, "gray"
    end

    -- style : nil (continu), true / "dashed" / "dashed:N" / nombre (tirets), "dotted" / "dotted:N" (billes)
    Mol.addBond = function(list, color, r, n, v, style)
        r = r or Mol.r
        n = n or 1
        if pt3d.isPoint3d(list[1]) then list = {list} end

        local mode, nb_items = nil, 5
        if type(style) == "boolean" and style then
            mode = "dashed"
        elseif type(style) == "number" then
            mode, nb_items = "dashed", style
        elseif type(style) == "string" then
            local m, count = style:match("^(%a+):?(%d*)$")
            mode = m -- "dashed" ou "dotted"
            if count ~= "" then nb_items = tonumber(count) end
        end

        for _, bond in ipairs(list) do
            local A, B = table.unpack(bond)
            local rA, colorA = findAtom(A)
            local rB, colorB = findAtom(B)
            local u = (B - A) / pt3d.abs(B - A)

            -- 1. Rayon des sous-liaisons et décalages selon la multiplicité n
            local r_sub, d, offsets
            if n == 1 then
                r_sub, d, offsets = r, 0, { Origin }
            else
                local w = (v ~= nil) and pt3d.prod(u, v) or nil
                if w == nil or pt3d.abs2(w) < 1e-8 then
                    local ref = (math.abs(u.z) < 0.9) and vecK or vecI
                    w = pt3d.prod(u, ref)
                end
                w = w / pt3d.abs(w)

                if n == 2 then
                    r_sub = 0.65 * r
                    d = 1.15 * r_sub
                    offsets = { d * w, -d * w }
                elseif n == 3 then
                    r_sub = 0.55 * r
                    d = 1.3 * r_sub
                    local w2 = pt3d.prod(u, w)
                    offsets = {
                        d * w,
                        d * (-0.5 * w + 0.8660254 * w2),
                        d * (-0.5 * w - 0.8660254 * w2)
                    }
                end
            end

            -- 2. Génération de chaque brin décalé (continu ou pointillé)
            for _, delta in ipairs(offsets) do
                local A1, B1 = A + delta, B + delta

                if mode == "dashed" or mode == "dotted" then
                    local trimA = math.sqrt(math.max(0, rA^2 - (d + r_sub)^2))
                    local trimB = math.sqrt(math.max(0, rB^2 - (d + r_sub)^2))
                    local P_start = A1 + trimA * u
                    local P_end   = B1 - trimB * u

                    if mode == "dotted" then
                        for k = 1, nb_items do
                            local P = P_start + (k / (nb_items + 1)) * (P_end - P_start)
                            local col = color or ((k <= nb_items / 2) and colorA or colorB)
                            table.insert(Mol.objects, {P, col, r_sub})
                        end
                    else
                        local L_vis = pt3d.abs(P_end - P_start)
                        local step = L_vis / nb_items
                        local dash_len = 0.55 * step
                        local offset_start = 0.225 * step

                        for k = 0, nb_items - 1 do
                            local D1 = P_start + (offset_start + k * step) * u
                            local D2 = D1 + dash_len * u
                            local col = color or ((k < nb_items / 2) and colorA or colorB)
                            table.insert(Mol.objects, {(D1+D2)/2, D1, D2, r_sub, col, 0, 0, 0})
                        end
                    end

                elseif color ~= nil or colorA == colorB then
                    -- Continu unicolore
                    table.insert(Mol.objects, {(A1+B1)/2, A1, B1, r_sub, color or colorA, rA, rB, d})
                else
                    -- Continu bicolore
                    local trimA = math.sqrt(math.max(0, rA^2 - (d + r_sub)^2))
                    local trimB = math.sqrt(math.max(0, rB^2 - (d + r_sub)^2))
                    local M_mid = ((A1 + trimA * u) + (B1 - trimB * u)) / 2
                    table.insert(Mol.objects, {(A1+M_mid)/2, A1, M_mid, r_sub, colorA, rA, 0, d})
                    table.insert(Mol.objects, {(M_mid+B1)/2, M_mid, B1, r_sub, colorB, 0, rB, d})
                end
            end
        end
    end

    return Mol
end

function ld.graph3d:Dmol(Mol)
    local function bondOptions(color, angle)
        local opt = "draw=none,left color="..color
        opt = opt..",right color="..color.."!30!black"
        opt = opt..",middle color="..color.."!50"
        opt = opt..",shading angle="..tostring(angle)
        return opt
    end
    local function bondSectionOptions(color)
        local opt = "draw=none,left color="..color
        opt = opt..",right color="..color.."!30!black"
        return opt
    end
    local function drawBond(a, b, r, color, rA, rB, d)
        d = d or 0
        local dA = math.sqrt(math.max(0, rA^2 - (d + r)^2))
        local dB = math.sqrt(math.max(0, rB^2 - (d + r)^2))
        local u = pt3d.normalize(b - a)
        local cyl = self:Cylinder_outline(a + dA * u, r, b - dB * u)
        self:Dpath3d(cyl.side, bondOptions(color, cyl.angle))
        if rA == 0 and rB == 0 then
            for _, p in ipairs(cyl.section) do
                self:Dpath3d(p, bondSectionOptions(color))
            end
        end
    end
    local function drawAtom(a, color, r)
        self:Dsphere(a, r, {color=color, mode=ld.mBorder, edgestyle="noline"})
    end

    table.sort(Mol.objects, function(e1, e2)
        return self:Observer_distance(e1[1]) < self:Observer_distance(e2[1])
    end)

    for _, obj in ipairs(Mol.objects) do
        if pt3d.isPoint3d(obj[2]) then
            drawBond(obj[2], obj[3], obj[4], obj[5], obj[6], obj[7], obj[8])
        else
            drawAtom(obj[1], obj[2], obj[3])
        end
    end
end

function ld.graph3d:Dmol_pov(Mol, options)
    require 'luadraw_povray'
    self:Pov_new(options)
    for _, obj in ipairs(Mol.objects) do
        if pt3d.isPoint3d(obj[2]) then
            --drawBond(obj[2], obj[3], obj[4], obj[5], obj[6], obj[7], obj[8])
            self:Pov_cylinder(obj[2], obj[4], obj[3], {color = ld.color2rgb(obj[5])} )
        else
            --drawAtom(obj[1], obj[2], obj[3])
            self:Pov_sphere( obj[1], obj[3], {color = ld.color2rgb(obj[2])} )
        end
    end
    self:Pov_exec()
    self:Pov_show()
end
