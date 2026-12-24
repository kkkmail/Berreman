namespace OpticalConstructor.Tests

open System
open Berreman.Constants
open Berreman.Geometry
open OpticalConstructor.Domain
open OpticalConstructor.Domain.Placement
open OpticalConstructor.Domain.BeamLayout
open Xunit

/// Spec 0046 — the ONE crossing law (`RayModel.crossElement`) and the Main-scene beam tree
/// (`BeamLayout`): a tilted element is crossed in three segments (in, bent inside, out areParallel to
/// the incoming ray) for every element kind; partially-reflecting elements open reflected side beams
/// that other elements snap onto; hosts that vanish fall back to the main beam; the element-menu ray
/// switches keep both-off unrepresentable; and the experiment captures follow the detectors.
/// Pure — no Avalonia type is touched.
module BeamLayoutTests =

    /// Absolute float tolerance (the `RayModelTests` / `PlacementTests` precedent).
    let private tol = 1.0e-9
    let private close (a : float) (b : float) : bool = abs (a - b) <= tol

    let private sub (a : Vector3) (b : Vector3) : Vector3 = Vector3.create (a.x - b.x) (a.y - b.y) (a.z - b.z)
    let private areParallel (a : Vector3) (b : Vector3) : bool = close ((a.normalized.dot b.normalized).value) 1.0
    let private dirOf (s : RaySegment) : Vector3 = (sub s.finish s.start).normalized

    let private el (id : string) (kind : CatalogueKind) (x : float) : LayoutElement =
        {
            id = Library.ElementId id
            placement = ElementPlacement.create kind { x = x * 1.0<meter>; y = 0.0<meter> }
            host = OnMainBeam
            zoom = ElementZoom 5.0
        }

    let private tilted (r2 : float) (e : LayoutElement) : LayoutElement =
        { e with placement = withR2 (Angle.degree (r2 * 1.0<deg>)) e.placement }

    let private tiltedOut (r3 : float) (e : LayoutElement) : LayoutElement =
        { e with placement = withR3 (Angle.degree (r3 * 1.0<deg>)) { e.placement with r3Locked = RotationFree } }

    let private onReflectedOf (host : string) (e : LayoutElement) : LayoutElement =
        { e with host = OnReflectedBeamOf (Library.ElementId host) }

    let private placedOf (id : string) (scene : SceneLayout) : PlacedElement =
        scene.elements |> List.find (fun p -> p.id = Library.ElementId id)

    /// The element with its reflected ray switched off, so only its transmitted path is drawn.
    let private transmitting (e : LayoutElement) : LayoutElement =
        { e with placement = { e.placement with emission = EmitTransmittedOnly } }

    /// source (x = -1) → transmit-only sample (x = 0, tilted by r2) → detector (x = 1).
    let private sampleScene (r2 : float) : LayoutElement list =
        [ el "src" LightSource -1.0; transmitting (tilted r2 (el "s" Sample 0.0)); el "det" Detector 1.0 ]

    /// As `sampleScene`, but the sample emits BOTH branches, so it opens a reflected side beam.
    let private bothScene (r2 : float) : LayoutElement list =
        [ el "src" LightSource -1.0; tilted r2 (el "s" Sample 0.0); el "det" Detector 1.0 ]

    // --- the crossing law ----------------------------------------------------

    [<Fact>]
    let ``a tilted element is entered on its front face, crossed by Snell's law, and left areParallel and shifted`` () =
        let centre = Vector3.zero
        let d = centralRayDirection
        let h = 0.025
        let theta1 = 30.0 * Math.PI / 180.0
        let n = Vector3.create (VectorScalar (cos theta1)) (VectorScalar (sin theta1)) VectorScalar.zero
        let c = RayModel.crossElement centre d n (h * 1.0<meter>)
        // The entry is on the FRONT face plane and on the incoming line through the centre; the exit on
        // the BACK face plane.
        Assert.True(close (((sub c.entry centre).dot n).value) -h, "entry on the front face")
        Assert.True(close (((sub c.exit centre).dot n).value) h, "exit on the back face")
        Assert.True(close ((sub c.entry centre).cross d).norm.value 0.0, "entry on the incoming line through the centre")
        // Inside: Snell with n = 1.0 → 1.5; the run entry → exit follows the inside direction.
        let theta2 = acos ((c.inside.dot n).value)
        Assert.True(close (sin theta1) (RayModel.refractiveIndexInside.value * sin theta2), "Snell's law inside")
        Assert.True(areParallel (sub c.exit c.entry) c.inside, "the inside run follows the refracted direction")
        // Out: areParallel to the incoming ray, laterally shifted by t·sin(θ1 − θ2) / cos θ2 (t = 2h).
        Assert.True(areParallel c.transmitted d, "the exit ray is areParallel to the incoming ray")
        let shift = ((sub c.exit centre).cross d).norm.value
        Assert.True(abs (shift - 2.0 * h * sin (theta1 - theta2) / cos theta2) < 1.0e-12, $"lateral shift {shift}")
        // The reflected ray leaves the entry at the mirror angle: equal angles to the normal.
        Assert.True(close ((c.reflected.dot n).value) (-((d.dot n).value)), "angle of reflection = angle of incidence")

    [<Fact>]
    let ``a zero-depth element is crossed at its centre and normal incidence goes straight through`` () =
        let centre = Vector3.create (VectorScalar 0.3) (VectorScalar -0.2) VectorScalar.zero
        let thin = RayModel.crossElement centre centralRayDirection (Vector3.create (VectorScalar 1.0) (VectorScalar 1.0) VectorScalar.zero) 0.0<meter>
        Assert.Equal(centre, thin.entry)
        Assert.Equal(centre, thin.exit)
        let square = RayModel.crossElement centre centralRayDirection centralRayDirection 0.025<meter>
        Assert.True(areParallel square.inside centralRayDirection && areParallel square.transmitted centralRayDirection)
        Assert.True(close square.exit.y.value centre.y.value, "no lateral shift at normal incidence")

    // --- the layout: three segments for every element -----------------------------------------

    [<Fact>]
    let ``a tilted sample is drawn in three segments, the first and the last parallel`` () =
        let scene = layout (sampleScene 30.0)
        match scene.segments with
        | [ toSample; inside; toDetector ] ->
            Assert.Equal(InFreeSpace, toSample.kind)
            Assert.Equal(InsideElement, inside.kind)
            Assert.Equal(InFreeSpace, toDetector.kind)
            Assert.True(areParallel (dirOf toSample) (dirOf toDetector), "segments 1 and 3 must be parallel")
            Assert.False(areParallel (dirOf inside) (dirOf toSample), "segment 2 (inside the sample) is bent")
            Assert.Equal(toSample.finish, inside.start)
            Assert.Equal(inside.finish, toDetector.start)
        | other -> Assert.Fail($"expected 3 segments, got %d{List.length other}")

    [<Fact>]
    let ``rotating the sample on R2 or R3 bends only the segment inside it; the exit stays areParallel to the beam`` () =
        let lastDir (elements : LayoutElement list) : Vector3 = (layout elements).segments |> List.last |> dirOf
        let insideDir (elements : LayoutElement list) : Vector3 =
            (layout elements).segments |> List.find (fun s -> s.kind = InsideElement) |> dirOf
        for r2 in [ 15.0; 30.0; 60.0 ] do
            Assert.True(areParallel (lastDir (sampleScene r2)) centralRayDirection, $"exit beam at R2 = %g{r2}")
        Assert.False(areParallel (insideDir (sampleScene 15.0)) (insideDir (sampleScene 60.0)), "the inside run follows R2")
        let outOfPlane = [ el "src" LightSource -1.0; transmitting (tiltedOut 25.0 (el "s" Sample 0.0)); el "det" Detector 1.0 ]
        Assert.True(areParallel (lastDir outOfPlane) centralRayDirection, "exit beam after an R3 tilt")
        Assert.True(abs (insideDir outOfPlane).z.value > 1.0e-3, "the inside run leaves the table plane under R3")

    [<Fact>]
    let ``the drawn incidence is the angle between an element's drawn face normal and its arriving beam`` () =
        let incidenceIn (scene : LayoutElement list) (id : string) : float =
            let element = scene |> List.find (fun e -> e.id = Library.ElementId id)
            ((placedOf id (layout scene)).incidenceOn element.placement).angle.degrees
        Assert.True(close (incidenceIn (sampleScene 30.0) "s") 30.0, "a sample at R2 30° meets its beam at 30°")
        Assert.True(close (incidenceIn (sampleScene 0.0) "s") 0.0, "an untilted sample meets its beam at 0°")
        Assert.True(close (incidenceIn (sampleScene 30.0) "src") 0.0, "the root has no arriving beam")
        Assert.True(close (incidenceIn (sampleScene 89.5) "s") 89.0, "an incidence past 89° is capped at 89°")
        Assert.Equal(Propagation.BranchTransmitted, BeamTree.TransmittedBeam.propagationBranch)
        Assert.Equal(Propagation.BranchReflected, BeamTree.ReflectedBeam.propagationBranch)

    [<Fact>]
    let ``the same law crosses every transmissive kind, and a detector at the end terminates the beam`` () =
        for kind in [ LinearPolarizer; CircularPolarizer; Lens; Sample ] do
            let scene = layout [ el "src" LightSource -1.0; transmitting (tilted 40.0 (el "x" kind 0.0)); el "det" Detector 1.0 ]
            Assert.Equal(3, List.length scene.segments)
            Assert.True(areParallel (dirOf (List.last scene.segments)) centralRayDirection, $"%A{kind} leaves parallel")
        // The last segment ends ON the detector's front face — nothing is drawn past it.
        let scene = layout (sampleScene 0.0)
        let det = placedOf "det" scene
        Assert.True(close (List.last scene.segments).finish.x.value (det.centre.x.value - 0.025), "the beam ends at the detector's face")

    [<Fact>]
    let ``a mirror reflects off its drawn front face and the downstream detector snaps onto the reflected ray`` () =
        let scene = layout [ el "src" LightSource -1.0; tilted 45.0 (el "m" FlatMirror 0.0); el "det" Detector 0.5 ]
        let det = placedOf "det" scene
        match det.incoming with
        | Some dir -> Assert.True(close dir.x.value 0.0 && close (abs dir.y.value) 1.0, $"the detector is on the reflected ray ({dir.x.value}, {dir.y.value})")
        | None -> Assert.Fail("the detector must receive a beam")
        Assert.Equal<PathStep list>(
            [ { element = Library.ElementId "src"; branch = BeamTree.TransmittedBeam }
              { element = Library.ElementId "m"; branch = BeamTree.ReflectedBeam } ],
            det.path)

    // --- reflected side beams ------------------------------------------------------------------

    [<Fact>]
    let ``an element on a sample's reflected ray snaps onto it, off its front face, at its along-beam gap`` () =
        let elements = bothScene 30.0 @ [ onReflectedOf "s" (el "rdet" Detector 0.4) ]
        let scene = layout elements
        let rdet = placedOf "rdet" scene
        let crossing = RayModel.crossElement (placedOf "s" scene).centre centralRayDirection (RayModel.faceNormal centralRayDirection (tilted 30.0 (el "s" Sample 0.0)).placement) 0.025<meter>
        Assert.Equal(OnReflectedBeamOf (Library.ElementId "s"), rdet.beam)
        match rdet.incoming with
        | Some dir -> Assert.True(areParallel dir crossing.reflected, "the detector receives the sample's reflected ray")
        | None -> Assert.Fail("the reflected detector must receive a beam")
        Assert.True(close ((sub rdet.centre crossing.entry).cross crossing.reflected).norm.value 0.0, "its centre is on the reflected ray")
        Assert.Contains({ element = Library.ElementId "s"; branch = BeamTree.ReflectedBeam }, rdet.path)
        // The main detector still receives the TRANSMITTED beam.
        Assert.Contains({ element = Library.ElementId "s"; branch = BeamTree.TransmittedBeam }, (placedOf "det" scene).path)

    [<Fact>]
    let ``a reflected ray with nothing on it is still drawn, open-ended, so there is something to attach to`` () =
        let scene = layout (bothScene 30.0)
        // EmitBoth sample: the reflected stub is drawn too (free-space run of openBeamLength off the entry).
        let stubs = scene.segments |> List.filter (fun s -> s.kind = InFreeSpace && close (sub s.finish s.start).norm.value (openBeamLength / 1.0<meter>))
        Assert.Single(stubs) |> ignore
        Assert.False(areParallel (dirOf (List.head stubs)) centralRayDirection, "the stub is the reflected ray")

    /// The operator's 004 scene (.manual/004): source, LP (-0.3), a sample (-0.1) tilted by -50°, a second
    /// LP (0.1), detector (1.0) — both LPs at normal incidence emit BOTH branches, so each back-reflects.
    let private operatorScene () : LayoutElement list =
        [ el "src" LightSource -1.0; el "lp1" LinearPolarizer -0.3; tilted -50.0 (el "s" Sample -0.1); el "lp2" LinearPolarizer 0.1; el "det" Detector 1.0 ]

    /// The free-space segments starting exactly at `start`.
    let private openFrom (start : Vector3) (scene : SceneLayout) : RaySegment list =
        scene.segments |> List.filter (fun s -> s.kind = InFreeSpace && close (sub s.start start).norm.value 0.0)

    [<Fact>]
    let ``a back-reflection stops on the element it travels back to, never running through it`` () =
        // Spec 0046: a polarizer transmits only, so the operator's two LPs are played by samples at normal
        // incidence (same drawn box) — each reflects straight back.
        let elements =
            operatorScene ()
            |> List.map (fun e ->
                match e.placement.catalogueKind with
                | LinearPolarizer -> { e with placement = ElementPlacement.create Sample e.placement.placementPoint }
                | LightSource | CircularPolarizer | Sample | Lens | FlatMirror | CurvedMirror | Detector -> e)
        let scene = layout elements
        let entryOf (id : string) : Vector3 =
            let p = placedOf id scene
            let e = elements |> List.find (fun x -> x.id = Library.ElementId id)
            match p.incoming with
            | Some d -> (RayModel.crossElement p.centre d (RayModel.faceNormal d e.placement) (e.halfDepth)).entry
            | None -> p.centre
        let sampleExit =
            let p = placedOf "s" scene
            match p.incoming with
            | Some d -> (RayModel.crossElement p.centre d (RayModel.faceNormal d (tilted -50.0 (el "s" Sample -0.1)).placement) 0.025<meter>).exit
            | None -> p.centre
        // LP2 reflects straight back: its open ray ends ON the sample's back face — at the sample's exit point —
        // so it lies exactly on the outgoing ray and never shows past the sample (the operator's 004 stray).
        let backFromLp2 = openFrom (entryOf "lp2") scene |> List.filter (fun s -> (dirOf s).x.value < 0.0)
        match backFromLp2 with
        | [ s ] -> Assert.True(close (sub s.finish sampleExit).norm.value 0.0, $"LP2's back-reflection must end at the sample's exit, ended at ({s.finish.x.value}, {s.finish.y.value})")
        | other -> Assert.Fail($"expected one back-reflection from LP2, got %d{List.length other}")
        // LP1 reflects straight back to the SOURCE: its open ray ends on the source's front face.
        let sourceFace = -1.0 + 5.0 * 0.08 / 2.0
        match openFrom (entryOf "lp1") scene |> List.filter (fun s -> (dirOf s).x.value < 0.0) with
        | [ s ] -> Assert.True(close s.finish.x.value sourceFace, $"LP1's back-reflection must end on the source's face, ended at x = {s.finish.x.value}")
        | other -> Assert.Fail($"expected one back-reflection from LP1, got %d{List.length other}")

    [<Fact>]
    let ``no ray starts before the source's face or ends past the detector's face`` () =
        let scene = layout (operatorScene ())
        let sourceFace = -1.0 + 5.0 * 0.08 / 2.0
        let detectorFace = 1.0 - 5.0 * 0.01 / 2.0
        for s in scene.segments do
            for p in [ s.start; s.finish ] do
                Assert.True(p.x.value >= sourceFace - tol, $"a ray reaches x = {p.x.value}, behind the source's face")
                Assert.True(p.x.value <= detectorFace + tol, $"a ray reaches x = {p.x.value}, past the detector's face")

    [<Fact>]
    let ``an open ray with nothing in its way is drawn at its full open length`` () =
        // The sample's reflected ray (R2 = -50°) climbs away from every element.
        let scene = layout (operatorScene ())
        let up = scene.segments |> List.filter (fun s -> s.kind = InFreeSpace && (dirOf s).y.value > 0.5)
        match up with
        | [ s ] -> Assert.True(close (sub s.finish s.start).norm.value (openBeamLength / 1.0<meter>))
        | other -> Assert.Fail($"expected the sample's one reflected ray, got %d{List.length other}")

    // --- the rotation pivot (spec 0046, a global option) ------------------------------------------

    /// The entry and exit points of the element `id` in a laid-out scene, crossing it the way the layout
    /// does for `pivot` (the face-pivot line runs through the incident face's middle).
    let private crossingOf (pivot : RotationPivot) (elements : LayoutElement list) (id : string) : RayModel.ElementCrossing * Vector3 =
        let scene = layoutWith pivot elements
        let p = placedOf id scene
        let e = elements |> List.find (fun x -> x.id = Library.ElementId id)
        match p.incoming with
        | Some d ->
            let n = RayModel.faceNormal d e.placement
            let crossing =
                match pivot with
                | PivotAtCentre -> RayModel.crossElement p.centre d n (e.halfDepth)
                | PivotAtIncidentFace ->
                    // The incident face's middle: half a depth back from the centre, against the light.
                    let halfDepthAlongLight = RayModel.centreBehindIncidentFace Vector3.zero d n (e.halfDepth)
                    RayModel.crossElementThrough (sub p.centre halfDepthAlongLight) p.centre d n (e.halfDepth)
            crossing, p.centre
        | None -> failwith $"%s{id} must receive a beam"

    [<Fact>]
    let ``about the incident face, the incident ray always enters at the same point however the element is tilted`` () =
        // The sample's beam point is x = 0 on the +X beam: about its incident face, the ray enters there.
        for r2 in [ 0.0; 15.0; 40.0; -60.0 ] do
            for r3 in [ 0.0; 20.0 ] do
                let s = tiltedOut r3 (tilted r2 (el "s" Sample 0.0))
                let crossing, _ = crossingOf PivotAtIncidentFace [ el "src" LightSource -1.0; transmitting s; el "det" Detector 1.0 ] "s"
                Assert.True(close (sub crossing.entry Vector3.zero).norm.value 0.0, $"R2 = %g{r2}, R3 = %g{r3}: entered at ({crossing.entry.x.value}, {crossing.entry.y.value}, {crossing.entry.z.value})")
        // About its centre (the default), the entry slides off as the element tilts.
        let centred, _ = crossingOf PivotAtCentre [ el "src" LightSource -1.0; transmitting (tilted 40.0 (el "s" Sample 0.0)); el "det" Detector 1.0 ] "s"
        Assert.False(close (sub centred.entry Vector3.zero).norm.value 0.0, "about the centre the entry moves with the tilt")

    [<Fact>]
    let ``about the incident face, a tilted element's exit is off the middle of its back face; at normal incidence it is on it`` () =
        let backFaceMiddle (pivot : RotationPivot) (r2 : float) : Vector3 * Vector3 =
            let elements = [ el "src" LightSource -1.0; transmitting (tilted r2 (el "s" Sample 0.0)); el "det" Detector 1.0 ]
            let crossing, centre = crossingOf pivot elements "s"
            let d = centralRayDirection
            let n = RayModel.faceNormal d (tilted r2 (el "s" Sample 0.0)).placement
            crossing.exit, RayModel.centreBehindIncidentFace centre d n 0.025<meter>
        let tiltedExit, tiltedMiddle = backFaceMiddle PivotAtIncidentFace 40.0
        Assert.False(close (sub tiltedExit tiltedMiddle).norm.value 0.0, "a tilted element's exit is off its back face's middle")
        let normalExit, normalMiddle = backFaceMiddle PivotAtIncidentFace 0.0
        Assert.True(close (sub normalExit normalMiddle).norm.value 0.0, "at normal incidence the exit is the back face's middle")
        // The ray still leaves parallel to the incoming beam.
        let scene = layoutWith PivotAtIncidentFace [ el "src" LightSource -1.0; transmitting (tilted 40.0 (el "s" Sample 0.0)); el "det" Detector 1.0 ]
        Assert.True(areParallel (dirOf (List.last scene.segments)) centralRayDirection)

    [<Fact>]
    let ``about the incident face, a mirror reflects at its beam point, so the reflected ray leaves the same point at every tilt`` () =
        for r2 in [ 30.0; 45.0; 60.0 ] do
            let scene = layoutWith PivotAtIncidentFace [ el "src" LightSource -1.0; tilted r2 (el "m" FlatMirror 0.0); el "det" Detector 0.5 ]
            let toDetector = scene.segments |> List.find (fun s -> close (sub s.start Vector3.zero).norm.value 0.0)
            Assert.False(areParallel (dirOf toDetector) centralRayDirection, $"R2 = %g{r2}: the ray leaves the mirror's beam point reflected")

    // --- detectors terminate their beam (spec 0046) -------------------------------------------------

    [<Fact>]
    let ``a detector terminates its beam: nothing behind it is lit, drawn to, or captured`` () =
        let elements = [ el "src" LightSource -1.0; transmitting (el "s" Sample -0.3); el "det2" Detector 0.0; el "det" Detector 1.0 ]
        let scene = layout elements
        Assert.Equal(Lit, (placedOf "det2" scene).light)
        Assert.Equal(Unlit, (placedOf "det" scene).light)
        // No segment reaches past the first detector's face.
        for s in scene.segments do
            Assert.True(s.finish.x.value <= -0.025 + tol && s.start.x.value <= -0.025 + tol, $"a ray reaches x = {max s.start.x.value s.finish.x.value}, behind the first detector")
        // Only the lit detector captures.
        let detectors = [ Library.ElementId "det2"; Library.ElementId "det" ]
        Assert.Equal<BeamTree.BeamBranch list>([ BeamTree.TransmittedBeam ], detectedBranches scene detectors (Library.ElementId "s") [ Library.ElementId "s" ])
        Assert.Empty(detectedBranches scene [ Library.ElementId "det" ] (Library.ElementId "s") [ Library.ElementId "s" ])

    [<Fact>]
    let ``the lit rays are listed main beam first, and the first one no detector ends is the free ray`` () =
        let withMainDetector = bothScene 30.0
        let scene = layout withMainDetector
        Assert.Equal<LitRay list>(
            [ { host = OnMainBeam; ends = EndsAtDetector }; { host = OnReflectedBeamOf (Library.ElementId "s"); ends = EndsOpen } ],
            scene.rays)
        Assert.Equal(Some (OnReflectedBeamOf (Library.ElementId "s")), scene.firstFreeRay)
        // A detector on that reflected ray leaves no free ray at all.
        let full = withMainDetector @ [ onReflectedOf "s" (el "rdet" Detector 0.4) ]
        Assert.Equal(None, (layout full).firstFreeRay)
        // With no detector anywhere, the main beam itself is the free ray.
        Assert.Equal(Some OnMainBeam, (layout [ el "src" LightSource -1.0; el "s" Sample 0.0 ]).firstFreeRay)

    [<Fact>]
    let ``a host whose reflected ray is gone, an unknown host, or a hosting loop falls back to the main beam`` () =
        // The sample's reflected ray switched off ⇒ the element sits on the main beam.
        let rOff =
            [ el "src" LightSource -1.0
              { (el "s" Sample 0.0) with placement = { (el "s" Sample 0.0).placement with emission = EmitTransmittedOnly } }
              onReflectedOf "s" (el "rdet" Detector 0.4) ]
        Assert.Equal(OnMainBeam, (placedOf "rdet" (layout rOff)).beam)
        Assert.Equal(OnMainBeam, (placedOf "x" (layout [ el "src" LightSource -1.0; onReflectedOf "gone" (el "x" Detector 0.5) ])).beam)
        // A loop (a on b's ray, b on a's ray) never strands both: every element is placed on a beam.
        let loop = [ el "src" LightSource -1.0; onReflectedOf "b" (el "a" Sample -0.2); onReflectedOf "a" (el "b" Sample 0.2) ]
        let scene = layout loop
        for p in scene.elements |> List.tail do
            match p.incoming with
            | Some _ -> ()
            | None -> Assert.Fail($"%s{p.id.value} must be placed on a beam")
        Assert.Contains(OnMainBeam, scene.elements |> List.tail |> List.map (fun p -> p.beam))

    [<Fact>]
    let ``only partially-reflecting elements open a reflected ray, and an element is never moved into its own subtree`` () =
        let elements =
            [ el "src" LightSource -1.0
              el "pol" LinearPolarizer -0.5
              el "m" FlatMirror -0.2
              el "s" Sample 0.0
              onReflectedOf "s" (el "pol2" CircularPolarizer 0.3)
              onReflectedOf "pol2" (el "det" Detector 0.6)
              el "lens" Lens 0.5 ]
        let ids (xs : Library.ElementId list) : string list = xs |> List.map (fun i -> i.value)
        // The source never moves; the mirror, the lens and both polarizers (spec 0046: T only) open no side
        // beam; the sample cannot host itself, so it has nowhere to move but the main beam.
        Assert.Empty(attachableHosts elements (Library.ElementId "src"))
        Assert.Equal<string list>([ "s" ], ids (attachableHosts elements (Library.ElementId "det")))
        Assert.Empty(attachableHosts elements (Library.ElementId "s"))
        Assert.Equal<Set<Library.ElementId>>(set [ Library.ElementId "pol2"; Library.ElementId "det" ], hostedUnder elements (Library.ElementId "s"))
        Assert.Equal(OpensReflectedBeam, SideBeam.ofPlacement (el "s" Sample 0.0).placement)
        Assert.Equal(NoSideBeam, SideBeam.ofPlacement (el "m" FlatMirror 0.0).placement)
        Assert.Equal(NoSideBeam, SideBeam.ofPlacement (el "src" LightSource 0.0).placement)
        Assert.Equal(NoSideBeam, SideBeam.ofPlacement { (el "lens" Lens 0.0).placement with emission = EmitBoth })
        Assert.Equal(NoSideBeam, SideBeam.ofPlacement { (el "pol" LinearPolarizer 0.0).placement with emission = EmitBoth })
        Assert.Equal(NoSideBeam, SideBeam.ofPlacement { (el "cp" CircularPolarizer 0.0).placement with emission = EmitBoth })

    // --- the element-menu ray switches -----------------------------------------------------------

    [<Fact>]
    let ``the ray switches keep both-off unrepresentable and leave mirrors, sources, detectors and reflect-only samples fixed`` () =
        let both = (el "s" Sample 0.0).placement
        let rOff = toggleRay BeamTree.ReflectedBeam EmitBoth both
        Assert.Equal(EmitTransmittedOnly, rOff.emission)
        // Switching off the LAST ray turns the other one back on.
        Assert.Equal(EmitReflectedOnly, (toggleRay BeamTree.TransmittedBeam EmitBoth rOff).emission)
        Assert.Equal(EmitBoth, (toggleRay BeamTree.ReflectedBeam EmitBoth rOff).emission)
        for kind in [ FlatMirror; CurvedMirror; Lens; LinearPolarizer; CircularPolarizer; LightSource; Detector ] do
            let p = (el "x" kind 0.0).placement
            Assert.Equal(p, toggleRay BeamTree.ReflectedBeam EmitBoth p)
            match rayControlOf EmitBoth p with
            | RaysFixed _ -> ()
            | RaysSwitchable -> Assert.Fail($"%A{kind} rays must be fixed")
        // A sample bound to a ThinFilm is observable in reflection only.
        let film = { (el "s" Sample 0.0).placement with emission = EmitReflectedOnly }
        Assert.Equal(film, toggleRay BeamTree.TransmittedBeam EmitReflectedOnly film)

    // --- what the experiments can capture ---------------------------------------------------------

    [<Fact>]
    let ``the captures follow the detectors: T behind the element, R on its reflected ray, both when both`` () =
        let detectors (scene : LayoutElement list) : Library.ElementId list =
            scene |> List.filter (fun e -> e.placement.catalogueKind = Detector) |> List.map (fun e -> e.id)
        let capturesOf (scene : LayoutElement list) (varied : string) : Experiments.MeasurementMode list =
            capturesFor (detectedBranches (layout scene) (detectors scene) (Library.ElementId varied) [ Library.ElementId "s" ])
        // Only the transmitted detector ⇒ only T.
        Assert.Equal<Experiments.MeasurementMode list>([ Experiments.CaptureTransmitted ], capturesOf (sampleScene 30.0) "s")
        // Only a reflected detector ⇒ only R.
        let rOnly = [ el "src" LightSource -1.0; tilted 30.0 (el "s" Sample 0.0); onReflectedOf "s" (el "rdet" Detector 0.4) ]
        Assert.Equal<Experiments.MeasurementMode list>([ Experiments.CaptureReflected ], capturesOf rOnly "s")
        // Both ⇒ T, R and Both — and varying the source (upstream of everything) sees both too.
        let both = bothScene 30.0 @ [ onReflectedOf "s" (el "rdet" Detector 0.4) ]
        let all = [ Experiments.CaptureTransmitted; Experiments.CaptureReflected; Experiments.CaptureBoth ]
        Assert.Equal<Experiments.MeasurementMode list>(all, capturesOf both "s")
        Assert.Equal<Experiments.MeasurementMode list>(all, capturesOf both "src")
        // A varied element the reflected detector cannot see (behind the sample on its transmitted
        // beam) only reaches the transmitted detector.
        let behind = both @ [ el "pol" LinearPolarizer 0.5 ]
        Assert.Equal<Experiments.MeasurementMode list>([ Experiments.CaptureTransmitted ], capturesOf behind "pol")
        // No detector ⇒ nothing.
        Assert.Empty(capturesOf [ el "src" LightSource -1.0; el "s" Sample 0.0 ] "s")

    // --- each detector's capture, decided per object (spec 0050 S8.1) ------------------------------

    [<Fact>]
    let ``each detector captures the branch its light leaves the last object by`` () =
        let elements =
            [ el "src" LightSource -1.0
              tilted 30.0 (el "s1" Sample 0.0)
              tilted 30.0 (el "s2" Sample 0.5)
              el "dT" Detector 1.0
              onReflectedOf "s2" (el "dR2" Detector 0.9)
              onReflectedOf "s1" (el "dR1" Detector 0.4) ]
        let scene = layout elements
        let src = Library.ElementId "src"
        let s1 = Library.ElementId "s1"
        let s2 = Library.ElementId "s2"
        let dT = Library.ElementId "dT"
        let dR2 = Library.ElementId "dR2"
        let dR1 = Library.ElementId "dR1"
        Assert.Equal<DetectorCapture list>(
            [ { detector = dT; branch = BeamTree.TransmittedBeam }
              { detector = dR2; branch = BeamTree.ReflectedBeam }
              { detector = dR1; branch = BeamTree.ReflectedBeam } ],
            detectorCaptures scene [ dT; dR2; dR1 ] src [ s1; s2 ])
        // With `s1` the only object, `dR2`'s light leaves it by T: `s2` is no object, so it decides nothing.
        Assert.Equal<DetectorCapture list>(
            [ { detector = dT; branch = BeamTree.TransmittedBeam }
              { detector = dR2; branch = BeamTree.TransmittedBeam }
              { detector = dR1; branch = BeamTree.ReflectedBeam } ],
            detectorCaptures scene [ dT; dR2; dR1 ] src [ s1 ])

    [<Fact>]
    let ``a detector whose path holds no object captures only light the varied element transmits`` () =
        let scene = layout [ el "src" LightSource -1.0; tilted 45.0 (el "m" FlatMirror 0.0); el "d" Detector 0.5; el "dUnlit" Detector 1.0 ]
        let d = Library.ElementId "d"
        let dUnlit = Library.ElementId "dUnlit"
        Assert.Equal(Unlit, (placedOf "dUnlit" scene).light)
        Assert.Equal<DetectorCapture list>(
            [ { detector = d; branch = BeamTree.TransmittedBeam } ],
            detectorCaptures scene [ d; dUnlit ] (Library.ElementId "src") [])
        // The mirror leaves its light by its primary, reflected branch: with nothing to reflect, nothing is captured.
        Assert.Empty(detectorCaptures scene [ d; dUnlit ] (Library.ElementId "m") [])

    [<Fact>]
    let ``the effective capture keeps an allowed request and otherwise takes the best the detectors allow`` () =
        let all = [ Experiments.CaptureTransmitted; Experiments.CaptureReflected; Experiments.CaptureBoth ]
        Assert.Equal(Some Experiments.CaptureReflected, effectiveCapture all Experiments.CaptureReflected)
        Assert.Equal(Some Experiments.CaptureTransmitted, effectiveCapture [ Experiments.CaptureTransmitted ] Experiments.CaptureBoth)
        Assert.Equal(Some Experiments.CaptureReflected, effectiveCapture [ Experiments.CaptureReflected ] Experiments.CaptureTransmitted)
        Assert.Equal(None, effectiveCapture [] Experiments.CaptureBoth)
