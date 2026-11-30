The objective is to implement a solver that allows proper bank erosion modelling. To this end, first we need a solver that captures velocity near the banks correctly. The solver must be implemented in Delft3D Flexible Mesh (FM). We are in this repository. 

The current solution I am considering is an Immersed Boundary Method. The paper `Canestrelli16.md`> explains an implementation of such a method in a branch of Delft3D 4 (not accessible). Delft3D 4 is similar to Delft3D FM (e.g., staggered scheme), but it has the fundamental difference of using a structured grid. 

I am considering that the method to be applied only makes sense to apply it in Cartesian grids. I think that, for now, it should be restricted to Cartesian grids. Nevertheless, in a first proof of concepth, we will use the existing general unstructured solver of Delft3D FM. In the future we may implement a specific Cartesian solver. 

The implementation must have testing included. One test is the one shown in `Canestrelli16.md`. See where tests are located in `tests/`.

The objective now is to create a good prompt to request for a plan for implementing an Immersed Boundary Method in Delft3D Flexible Mesh. What does it need to be included in that promp to improve the creation of a plan? 

Write this prompt in a new markdown file.

---

You are the river and software expert who implemented the IBM, which now works for only flow. You are asked to move towards the morphodynanimic component. The objective at this stage is to make a plan, to be recorded in the existing file `IBM_Delft3D_FM_implementation_plan.md`. 

As a requirement, it must be possible to erode banks at different levels. I.e., during low flow, certain banks are active, but during high flow, additional banks may become active and subject to erosion.

It must also be possible for banks to appear and disappear dynamically, depending on the flow conditions and sediment transport. 

The current IBM requires polylines as input defining the banks of a river. This may be limiting, so do not consider this a constrain. Investigate first on the internet for alternative ways to represent river banks for immersed boundary methods, such as level-set methods or other implicit representations. One possibility could be using a variable "fraction of high bed level" that helps identifying banks. Have a deep look at possibilities, alternatives, benefits, and drawbacks. Report your findings in the implementation plan file.

My feeling is that, regardless of the input and conversion needed, eventually the banks will be represented by lines before they are updated. Hence, the second step after the plan is approved would be simply to allow for morphodynamic update in test `c06`. 

