# Package luadraw for LuaLaTeX version 3.8

* The *luadraw* package defines the environment of the same name, which lets you create mathematical graphs (2D and 3D) using the Lua language. These graphs are ultimately drawn by TikZ (and automatically saved), so why make them in Lua? Because Lua brings all the power of a simple, efficient programming language, capable of performing calculations, using TikZ's graphics capabilities.  
Run `l3build install` ([`l3build`](https://ctan.org/pkg/l3build) required) or
copy *files* into texmf/tex/lualatex/luadraw/ 
and copy *doc* into texmf/doc/lualatex/luadraw/

* Le paquet *luadraw* définit l'environnement du même nom, celui-ci permet de créer des graphiques mathématiques (2D et 3D) en utilisant le langage Lua. Ces graphiques sont dessinés au final par TikZ (et automatiquement sauvegardés), alors pourquoi les faire en Lua ? Parce que celui-ci apporte toute la puissance d'un langage de programmation simple, efficace, capable de faire des calculs, tout en utilisant les possibilités graphiques de TikZ.  
Exécutez `l3build install` ([`l3build`](https://ctan.org/pkg/l3build) est requis) ou
 copier le contenu de *files* dans : texmf/tex/lualatex/luadraw/  
 et copier le contenu de *doc*  : texmf/doc/lualatex/luadraw/
 
**Version 3.8**

* Added a new module: *luadraw_hyperbolicg*, this allows constructions and drawings in hyperbolic geometry in the model of the Poincaré half-plane (Im(z) > 0) or in that of the Poincaré disk (|z| < 1).

* Added a new module: *luadraw_mol*, which allows for the (basic) drawing of molecules according to the “ball-and-stick” model.
    
* Added the functions *ld.inside3d(S,P)* and *ld.outside3d(S,P)*. The first returns true if the solid *S* (a list of facets or a polyhedron) is inside the convex solid *P* (a list of facets or a polyhedron), and returns false otherwise. The second returns true if *S* is outside *P*, and returns false otherwise.    
    
* In the *luadraw_linprog* module: added the *inverse=true/false* option to the *g:DlinprogHalfPlanes()* method, allowing the user to choose which half-plane should be filled.

* In the *luadraw_fields* module: the *length* option for the *ld.field()* function and the *g:Dvectorfield()* and *g:Dgradientfield()* methods can also take the values ​​*"norm"* or {"norm",scale}; in both cases, the length of the vectors is proportional to their norm.

* In the *luadraw_spherical* module: added the *fill* and *fillopacity* options for the *g:DSplane()* method.
    
* The function *ld.implicit* now supports a second syntax: *ld.implicit(f,grid)*, where *grid={{x_1,\ldots,x_n}, {y_1,\ldots,y_m}}*. This also applies to the method *g:Dimplicit()*.    

* Added the function *ld.color2rgb()* which converts a string representing a color into an array {r,g,b}.
    
* Added the option *gradient=true/false* for the methods *g:Dsphere()*, *g:Dcut_sphere()*, *g:Define_sphere()*, *g:Dhalf_sphere()*, *g:Dquater_sphere()* and *g:Deighth_sphere()* (the last four are in the module *luadraw_spherical*).

* Bug fixes...

 
**Version 3.7**

* Added the function *ld.poly2graph()* which allows converting a polyhedron into a graph.
    
* Added the *g:Dpolyline2()* method; it functions the same way as the *g:Dpolyline()* method, except that the list of points—in addition to complex numbers—may also contain TikZ nodes expressed as strings.

* For the methods *g:Cylinder_outline()*, *g:Cone_outline()*, and *g:Frustum_outline()*: the returned result contains two additional fields: the *hiddenside* field and the *hiddensection* field.
    
* In the module *luadraw_decorations*: added the method *g:Dangle3d()* which draws a right angle in space with options to paint the parallelogram and to add a label.
    
* Added the method *g:Dmarkseg3d()* which allows marking a segment of space with small segments.
    
* Added new 3D projection modes: *"yx"*, *"zx"*, *"zy"*, *"osi"*, *"yOx"*, *"zOx"*, and *"zOy"*, which are the "symmetrical" versions of the modes *"xy"*, *"xz"*, *"yz"*, *"iso"*, *"xOy"*, *"xOz"*, and *"yOz"*.
    
* Addition of the function *ld.cutfacet2()*, which allows for the cutting of a list of facets (or a polyhedron) by an implicit surface defined by the equation *f(x,y,z)=0*, subject to certain conditions on *f*.
    
* In the *luadraw_spherical* module, three methods have been added: *g:Dhalf_sphere()*, *g:Dquater_sphere()*, and *g:Dheighth_sphere()*.

* For the *g:Dcut_sphere()* method, the following options have been added: *section=""*, which controls whether or not the circular section is drawn, and *outline=false*, which controls whether or not the outline of the spherical part is drawn.
    
* Bug fixes...    
