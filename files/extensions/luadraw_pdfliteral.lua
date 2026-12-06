-- luadraw_pdfliteral.lua
-- date 2026/12/06
-- version 3.8
-- Copyright 2026 Patrick Fradin
-- This work may be distributed and/or modified under the
-- conditions of the LaTeX Project Public License.
-- The latest version of this license is in
--   https://www.ctan.org/license/lppl

--To write the following to the PDF stream:
--a large number of 2D paths or polylines
--a cloud of numerous points
--a large list of 3D facets.

local ld = luadraw
local cpx = ld.cpx
local toComplex = cpx.toComplex
local strReal = ld.strReal
local tblInsert = table.insert
local tblAppend = table.append

function ld.graph:bpCoord(z) -- coordinates, conversion cm -> bp
    z = toComplex(z)
    local a, b = self:coord(z.re,z.im)
    local c = 28.3464567
    return  strReal(a*c,2).." "..strReal(b*c,2) -- two decimals
end

local function bp(x)
    return strReal(x*72/72.27,2)
end

local function convcolor(str)
    if (type(str) == "string") and (str ~= "none")  then
        return ld.color2rgb(str)
    else return str
    end
end

local function addstyle(literalstr, style)
    if style == "solid" then
        tblInsert(literalstr,"0 J") -- line cap butt
        tblInsert(literalstr,"[] 0 d") -- solid line
    elseif style == "dashed" then 
        tblInsert(literalstr,"0 J") -- line cap butt
        tblInsert(literalstr,"["..bp(2.5).." "..bp(2).."] 0.0 d") -- dashed line
    elseif style == "dotted" then 
        tblInsert(literalstr,"1 J") -- line cap butt
        tblInsert(literalstr,"[0.0".." "..bp(3).."] 0.0 d") -- dotted line
    end
end

function ld.graph:Dliteralpath(...)
-- path1, args1, path2, args2, ...
-- args = {fill=rgb table, draw=rgb table}, fill="none" => no fill, draw="none" => no line (fill is solid)
    local fill, draw, width, style, ends = {}, {}, {}, ""
    local literalstr = {}
    local strstyle, strcolor, strfill, strdraw, strwidth = "" 
    local idmatrix = ld.isID(self.matrix)
    --local oldlinewidth = self.param.linewidth
    --local oldlinecolor = self.param.linecolor 
    --local oldfillcolor = self.param.fillcolor 
    
    local function apath(path,args)
        fill = args.fill or fill
        draw = args.draw or draw
        draw = convcolor(draw)
        fill = convcolor(fill)
        width = args.width or width
        style = args.style or style
        if path[2] ~= "m" then tblInsert(path,2,"m") end
        if (draw == "none") and (fill == "none") then return -- no fill, no stroke
        elseif (draw == "none") then ends = "f" -- only fill
        elseif (fill == "none") then ends = "S" -- only stroke
        else ends = "B" -- fill and stroke
        end 
        if style ~= strstyle then
            addstyle(literalstr,style)
            strstyle = style
        end
        if (type(fill) == "table") and (#fill == 3) then
            strcolor = strReal(fill[1],3).." "..strReal(fill[2],3).." "..strReal(fill[3],3)
            if strcolor ~= strfill then
                tblInsert(literalstr,strcolor.." rg" ) -- fill color
                strfill = strcolor
            end
        end
        if (type(draw) == "table") and (#draw == 3) then
            strcolor = strReal(draw[1],3).." "..strReal(draw[2],3).." "..strReal(draw[3],3)
            if strcolor ~= strdraw then
                tblInsert(literalstr,strcolor.." RG" ) -- line color
                strdraw = strcolor
            end
        end
        if (type(width) == "number") then
            strcolor = strReal(width/10*ld.pt*28.3464567,3)
            if strcolor ~= strwidth then
                tblInsert(literalstr,strcolor.." w" ) -- line width
                strwidth = strcolor
            end
        end           
        local aux = {}
        if not idmatrix then path = self:Mtransform( ld.convpath(path) ) -- only "m", "l", "b" and "cl"
        else path = ld.convpath(path)
        end
        local last
        for _,z in ipairs(path) do -- only "m", "l", "b" and "cl"
            if z == "m" then
                tblInsert(literalstr, self:bpCoord(aux[#aux]).." m")
                aux = {}
            elseif z == "l" then
                for _,c in ipairs(aux) do
                    local bpcoord = self:bpCoord(c)
                    if  last ~= bpcoord then tblInsert(literalstr, bpcoord.." l") end
                    last = bpcoord
                end
                aux = {}
            elseif z == "b" then
                local c1, c2, c3 = table.unpack(aux)
                tblInsert(literalstr, self:bpCoord(c1).." "..self:bpCoord(c2).." "..self:bpCoord(c3).." c")
                aux = {}
            elseif z == "cl" then
                if ends == "B" then ends = "b" else tblInsert(literalstr, "h") end
            else tblInsert(aux,z)
            end            
        end
        tblInsert(literalstr, ends)
    end
    
    local n = select("#", ...)  -- Nombre total d'arguments
    for i = 1, n-1, 2 do   -- Pas de 2 (1,3,5...)
        local path, args = select(i, ...)  -- Récupère les 2 args
        if path ~= nil then apath(path,args) end
    end
    self:Writeln("\\luadrawLiteral{"..table.concat(literalstr,"\n").."}")
    --self.param.linewidth = nil; self.param.linecolor = nil; self.param.fillcolor = nil
    --self:Linewidth(oldlinewidth); self:Linecolor(oldlinecolor); self:Filloptions(nil,oldfillcolor)
end

function ld.graph:Dliteralpolyline(...)
-- polyline1, args1, polyline2, args2, ...
-- args = {fill= rgb table, draw=rgb table, close = false}, fill="none" => no fill, draw="none" => no line (fill is solid)
    local fill, draw, width, style, ends = {}, {}, {}, ""
    local close = false
    local literalstr = {}
    local strstyle, strcolor, strfill, strdraw, strwidth = ""
    local idmatrix = ld.isID(self.matrix)
    --local oldlinewidth = self.param.linewidth
    --local oldlinecolor = self.param.linecolor 
    
    local function apolyline(polyline,args)
        if (type(polyline[1]) == "number") or cpx.isComplex(polyline[1]) then
            polyline = {polyline}
        end
        fill = args.fill or fill
        draw = args.draw or draw
        draw = convcolor(draw)
        fill = convcolor(fill)
        width = args.width or width
        style = args.style or style
        if args.close ~= nil then close = args.close end
        if style ~= strstyle then
            addstyle(literalstr,style)
            strstyle = style
        end
        if (draw == "none") and (fill == "none") then return -- no fill, no stroke
        elseif (draw == "none") then ends = "f" -- only fill
        elseif (fill == "none") then 
            if close then ends = "s" else ends = "S" end-- only stroke
        elseif close then ends = "b"
        else ends = "B" -- fill and stroke
        end 
        if (type(fill) == "table") and (#fill == 3) then
            strcolor = strReal(fill[1],3).." "..strReal(fill[2],3).." "..strReal(fill[3],3)
            if strcolor ~= strfill then
                tblInsert(literalstr,strcolor.." rg" ) -- fill color
                strfill = strcolor
            end
        end
        if (type(draw) == "table") and (#draw == 3) then
            strcolor = strReal(draw[1],3).." "..strReal(draw[2],3).." "..strReal(draw[3],3)
            if strcolor ~= strdraw then
                tblInsert(literalstr,strcolor.." RG" ) -- line color
                strdraw = strcolor
            end
        end
        if (type(width) == "number") then
            strcolor = strReal(width/10*ld.pt*28.3464567,3)
            if strcolor ~= strwidth then
                tblInsert(literalstr,strcolor.." w" ) -- line width
                strwidth = strcolor
            end
        end              
        local aux = {}
        if not idmatrix then polyline = self:Mtransform( polyline ) end
        local last
        for _,cp in ipairs(polyline) do
            for k,z in ipairs(cp) do 
                z = cpx.toComplex(z)
                if k == 1 then tblInsert(literalstr, self:bpCoord(z).." m") 
                else
                    local bpcoord = self:bpCoord(z)
                    if  last ~= bpcoord then tblInsert(literalstr, bpcoord.." l") end
                    last = bpcoord
                end
            end
            --if close then tblInsert(literalstr, "h") end
            tblInsert(literalstr, ends)
        end
    end
    
    local n = select("#", ...)  -- Nombre total d'arguments
    for i = 1, n-1, 2 do   -- Pas de 2 (1,4,7...)
        local polyline, args = select(i, ...)  -- Récupère les 2 args
        if polyline ~= nil then apolyline(polyline,args) end
    end
    self:Writeln("\\luadrawLiteral{"..table.concat(literalstr,"\n").."}")
    --self.param.linewidth = nil; self.param.linecolor = nil
    --self:Linewidth(oldlinewidth); self:Linecolor(oldlinecolor)
end

function ld.graph:Dliteraldots(...)
-- {dots1}, args1, {dots2}, args2, ...
-- args = {color=rgb table, width=line width}
    local draw, width = {}, {}
    local close = false
    local literalstr = {"1 J", "[] 0 d"} -- line cap round et solid style
    local strcolor, strdraw, strwidth
    local idmatrix = ld.isID(self.matrix) 
    local oldlinestyle = self.param.linestyle
    local oldlinewidth = self.param.linewidth
    local oldlinecolor = self.param.linecolor
    local oldlinecap = self.param.linecap
    --self:Linecap("round"); self:Linestyle("solid")
    
    local function adots(dots,args)
        if (type(dots[1]) == "number") or cpx.isComplex(dots[1]) then
            dots = {dots}
        end
        draw = args.color or draw
        draw = convcolor(draw)
        width = args.width or width
        if (draw == "none") then return  end -- no stroke
        if (type(draw) == "table") and (#draw == 3) then
            strcolor = strReal(draw[1],3).." "..strReal(draw[2],3).." "..strReal(draw[3],3)
            if strcolor ~= strdraw then
                tblInsert(literalstr,strcolor.." RG" ) -- line color
                strdraw = strcolor
            end
        end
        if (type(width) == "number") then
            strcolor = strReal(width/10*ld.pt*28.3464567,3)
            if strcolor ~= strwidth then
                tblInsert(literalstr,strcolor.." w" ) -- line width
                strwidth = strcolor
            end
        end        
        local aux = {}
        if not idmatrix then dots = self:Mtransform( dots ) end
        local last
        for _,cp in ipairs(dots) do
            for k,z in ipairs(cp) do 
                z = cpx.toComplex(z)
                local bpcoord = self:bpCoord(z)
                tblInsert(literalstr, bpcoord.." m") 
                tblInsert(literalstr, bpcoord.." l")
            end
        end
        tblInsert(literalstr, "S") -- stroke
    end
    
    local n = select("#", ...)  -- Nombre total d'arguments
    for i = 1, n-1, 2 do   -- Pas de 2 (1,3,5...)
        local dots, args = select(i, ...)  -- Récupère les 2 args
        if dots ~= nil then adots(dots,args) end
    end
    self:Writeln("\\luadrawLiteral{"..table.concat(literalstr,"\n").."}")
    --self.param.linewidth = nil; self.param.linecolor = nil
    --self:Lineoptions(oldlinestyle,oldlinecolor,oldlinewidth)
    --self:Linecap(oldlinecap)
end


if ld.graph3d ~= nil then
    local pt3d = ld.pt3d
    local M = pt3d.M
    
    function ld.graph3d:Dliteralfacet(...) --Dliteralfacet(F1,args1, F2,args2, ...)
    -- dessine une liste de facettes F (avec coordonnées 3d)
    -- args est une table à 11 champs :
    -- args = {mode=0/1/2/3/4/5, contrast=1, backcull=true/false,clip=false, edgecolor=default, edgewidth=defaut, twoside=true/false, color=ld.White, usepalette=nil}    
        --mode=0: arêtes seulement
        --mode=1 et 2: faces peintes couleur unie+arêtes visibles
        --mode=3 et 4 faces peintes couleur nuancée+arêtes visibles
        --mode=5 faces peintes couleur nuancée pas d'arêtes
        local mode = 3
        local contrast = 1
        local edgecolor = ld.Black
        local edgewidth = self.param.linewidth
        local backcull = false
        local twoside = true
        local reverse = false
        local clip = false
        local color = ld.White
        local sort = "painter" -- or "none"
        local usepalette = nil
        local opacity = self.param.fillopacity
        local S, face, args = {}
        local literalstr = {}
        local strcolor, strfill, strdraw, strwidth 
        for k,F in ipairs{...} do
            if k%2 == 1 then 
                face = F
                if face.vertices ~= nil then face = ld.poly2facet(face) end
            else
                args = F
                if args.mode == nil then args.mode = mode else mode = args.mode end
                if args.sort ~= nil then sort = args.sort end
                if args.contrast == nil then args.contrast = contrast else contrast = args.contrast end
                if args.edgecolor == nil then args.edgecolor = edgecolor 
                else 
                    args.edgecolor = convcolor(args.edgecolor)
                    edgecolor = args.edgecolor 
                end
                if args.edgewidth == nil then args.edgewidth = edgewidth else edgewidth = args.edgewidth end
                if args.backcull == nil then args.backcull = backcull else backcull = args.backcull end
                if args.clip == nil then args.clip = clip else clip = args.clip end
                if args.color == nil then args.color = color 
                else 
                    args.color = convcolor(args.color)
                    color = args.color 
                end
                if args.twoside == nil then args.twoside = twoside else twoside = args.twoside end
                if args.reverse == nil then args.reverse = reverse else reverse = args.reverse end
                if reverse then face = ld.reverse_face_orientation(face) end
                if args.usepalette == nil then args.usepalette = usepalette else usepalette = args.usepalette end
                if pt3d.isPoint3d(face[1]) then face = {face} end
                if args.clip then face = ld.clip3d(face,self:Box3d()) end
                if not ld.isID3d(self.matrix3d) then face = self:Mtransform3d(face) end -- on applique la matrice de transformation
                if args.backcull then face = self:Sortfacet(face, true) end
                if args.usepalette == nil then
                    args.getcolor = function(f)
                        return args.color
                    end
                else
                    local pal, mode, minmax = table.unpack(args.usepalette)
                    args.getcolor = ld.define_getcolor(face,pal,mode,args.color,minmax)
                end            
                for _, f in ipairs(face) do
                    tblInsert(f,args) -- chaque facette est accompagnée de ses arguments
                    tblInsert(S,f)
                end
            end
        end
        local oldmatrix = self.matrix3d
        self.matrix3d = ld.ID3d
        if sort == "painter" then
            S = self:Sortfacet(S)
        elseif sort == "topo" then
            --S = self:SortfacetTopo(S)
        elseif sort ~= "none" then
            return
        end
        for _,F in ipairs(S) do
            args = table.remove(F)
            local ends = "b" -- fill and stroke
            local f1 = self:Mtransform(self:Proj3d(F)) -- conversion 3D -> 2D
            local color = args.color
            if (args.mode == ld.mWireframe) then -- arêtes seulement (mWireframe)
                if args.usepalette ~= nil then 
                    args.edgecolor = args.getcolor(F)
                end
            elseif (args.mode == ld.mFlat) or (args.mode == ld.mFlatHidden) then --faces unies
                color = args.getcolor(F)
            else --mode = 3,4 ou 5 faces peintes
                color = self:Adjust_color(F,args.getcolor(F),args.contrast,args.twoside,true)        
            end
            local strcolor = strReal(color[1],3).." "..strReal(color[2],3).." "..strReal(color[3],3)
            if args.mode ~= ld.mWireframe then
                if strcolor ~= strfill then
                    tblInsert(literalstr,strcolor.." rg" ) -- fill color
                    strfill = strcolor
                end
            end
            if (args.mode ~= ld.mShadedOnly) then
                local wd = strReal(args.edgewidth/10*ld.pt*28.3464567,3)
                if wd ~= strwidth then
                    tblInsert(literalstr,wd.." w" ) -- line width
                    strwidth = wd
                end
            end
            if (args.mode == ld.mShadedOnly) then
                if (opacity == 1) then
                    if strcolor ~= strdraw then
                        tblInsert(literalstr,strcolor.." RG" ) -- line color same as fill color
                        strdraw = strcolor
                    end
                else ends = "f" --fill only
                end
            elseif args.mode == ld.mWireframe then 
                ends = "s" -- close and stroke only
            end
            if (ends ~= "f") and (args.mode ~= ld.mShadedOnly) then
                strcolor = strReal(args.edgecolor[1],3).." "..strReal(args.edgecolor[2],3).." "..strReal(args.edgecolor[3],3)
                if strcolor ~= strdraw then
                    tblInsert(literalstr,strcolor.." RG" ) -- line color
                    strdraw = strcolor
                end  
            end
            local n = #f1
            tblInsert(literalstr, self:bpCoord(f1[1]).." m")
            for k = 2, n-1 do
                tblInsert(literalstr, self:bpCoord(f1[k]).." l")
            end
            tblInsert(literalstr, self:bpCoord(f1[n]).." l") -- facet inserted
            tblInsert(literalstr, ends) -- facet inserted        
        end
        self:Writeln("\\luadrawLiteral{"..table.concat(literalstr,"\n").."}")
        self.matrix3d = oldmatrix
    end
    
    function ld.graph3d:Dliteralscene3d(...)
    -- construit et affiche une scène 3d
        self.Scene3d = Tscene3d:new()
        sortedcount = 0
        ld.nbsplit = 0
        local listfacet, listwall, listseg, listdot, listhidden = {}, {}, {}, {}, {}, {}
        for _, element in ipairs{...} do -- element = { {objet 3d},...},et un objet 3d = {"seg",...} ou {"facet",...}
            for _, object in ipairs(element) do
                local type = table.remove(object,1)
                if type == "facet" then 
                    tblAppend(listfacet, object) 
                elseif type == "wall" then
                    tblInsert(listwall, object) 
                elseif type == "seg" then
                    tblInsert(listseg, object) 
                elseif type == "dot" then
                    tblInsert(listdot, object) 
                elseif type == "hidden" then
                    tblInsert(listhidden, object)
                end
            end
        end
        for _, F in ipairs(listwall) do -- insertion de facettes séparatrices
            self.Scene3d:Addsep(table.unpack(F))
        end
        for _, F in ipairs(listfacet) do -- insertion des facettes 
            self.Scene3d:Addfacet(table.unpack(F))
        end    
        for _, S in ipairs(listseg) do -- insertion des segments
            local lseg, style, color, width, opacity, local_tikz = table.unpack(S)
            for _, seg in ipairs(lseg) do -- lseg est la liste dess segments
                self.Scene3d:Addseg(seg,style,color,width,opacity,self.Normal,local_tikz)
            end
        end
        for _, D in ipairs(listdot) do -- insertion des points
            local ldot, style, color, scale = table.unpack(D)
            for _, dot in ipairs(ldot) do -- ldot est la liste des points
                self.Scene3d:Adddot(dot,style,color,scale,self.Normal)
            end
        end
        print("\n element in tree=",self.Scene3d:nb())
        print("split facet=",ld.nbsplit)
        self:Saveattr()
        self.matrix3d = ld.ID3d
        local scene = self.Scene3d:Literaldisplay(self)
        --self:Dliteralpolyline( table.unpack(scene) )
        --self:Filloptions("none",nil,1)
        if #listhidden > 0 then
            for _, H in ipairs(listhidden) do
                local L, color, width, style = table.unpack(H)
                color = color or {}
                width = width or {}
                style = style or ""
                --self:Lineoptions(style,color,width)
                --self:Dpolyline3d(L)
                tblInsert(scene,self:Proj3d(L)); 
                tblInsert(scene,{fill="none",draw=color,width=width,style=style,close=false})
            end
        end
        if (scene ~= nil ) and (#scene > 0) then 
            self:Linecap("round")
            self:Dliteralpolyline( table.unpack(scene) ) 
        end
        self:Restoreattr()
    end
    
end
