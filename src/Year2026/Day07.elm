module Year2026.Day07 exposing (Input1, Input2, Output1, Output2, compute1, compute2, input_, main, parse1, parse2, tests1, tests2)

import Advent
  exposing
    ( Test
      -- , unsafeToInt
      -- , unsafeMaybe
    )
import Dict exposing (Dict)
import List.Extra
import Maybe.Extra
import Set exposing (Set)



-- 1. TYPES (what is the best representation of the problem?)


type alias Input1 =
  List Hint


type alias Input2 =
  List Hint


type alias XY =
  ( Int, Int )


type alias Name =
  String


type Hint
  = Abs Name XY
  | Rel Name Name XY
  | Mid Name Name Name


type alias Output1 =
  XY


type alias Output2 =
  XY



-- 2. PARSE (mangle the input string into the representation we decided on)


parse1 : String -> Input1
parse1 string =
  string
    |> String.lines
    |> List.map parseLine


parseLine : String -> Hint
parseLine line =
  case String.split " " line of
    [ name, "is", "at", xy ] ->
      Abs name (parseXY xy)

    [ name, "is", dxy, "from", other ] ->
      Rel name other (parseXY dxy)

    [ name, "is", "between", a, "and", b ] ->
      Mid name a b

    _ ->
      Debug.todo "weird line"


parse2 : String -> Input2
parse2 string =
  parse1 string


parseXY : String -> XY
parseXY str =
  case String.split "," str of
    [ x, y ] ->
      ( Advent.unsafeToInt x, Advent.unsafeToInt y )

    _ ->
      Debug.todo "weird xy"



-- 3. COMPUTE (actually solve the problem)


names : Hint -> List Name
names hint =
  case hint of
    Abs a _ ->
      [ a ]

    Rel a b _ ->
      [ a, b ]

    Mid a b c ->
      [ a, b, c ]


solveEverything : Name -> List Hint -> XY
solveEverything goal hints =
  {-
     Let's represent this as a linear system (matrix) - actually two, one for X and one for Y.
     Columns represent the names, rows represent hints.
     The RHS is the X or Y coordinate value.

     Example for X:

                               A     B    C      X
          Abs A (10,_)   -> [  1,    0,   0 ] [ 10 ]
          Rel B A (20,_) -> [ -1,    1,   0 ] [ 20 ]
          Mid C A B      -> [ -0.5, -0.5, 1 ] [  0 ]

     Translate into:

         solveLinearSystem [[1,0,0],[-1,1,0],[-0.5,-0.5,1]] [10,20,0]
         --> [10,30,20] -- ax = 10, bx = 30, cx = 20

  -}
  let
    -- Speed optimization: let's make the matrix smaller by filtering out columns (names) we don't care about
    namesReachableFromGoal : Set Name
    namesReachableFromGoal =
      reachableNames Set.empty [ goal ] hints

    namesReachableFromGoal_ : List Name
    namesReachableFromGoal_ =
      Set.toList namesReachableFromGoal

    relevantHints : List Hint
    relevantHints =
      hints
        |> List.filter
            (\hint ->
              Set.intersect
                namesReachableFromGoal
                (Set.fromList (names hint))
                |> Set.isEmpty
                |> not
            )
  in
  let
    solveForCoord : (XY -> Int) -> List (Maybe Float)
    solveForCoord getter =
      Advent.solveLinearEquations
        (relevantHints
          |> List.map
              (\hint ->
                namesReachableFromGoal_
                  |> List.map
                      (\col ->
                        case hint of
                          Abs a _ ->
                            if col == a then
                              1

                            else
                              0

                          Rel a b _ ->
                            if col == a then
                              1

                            else if col == b then
                              -1

                            else
                              0

                          Mid a b c ->
                            if col == a then
                              1

                            else if col == b || col == c then
                              -0.5

                            else
                              0
                      )
              )
        )
        (relevantHints
          |> List.map
              (\hint ->
                case hint of
                  Abs _ xy ->
                    getter xy |> toFloat

                  Rel _ _ dxy ->
                    getter dxy |> toFloat

                  Mid _ _ _ ->
                    0
              )
        )
        |> Advent.unsafeMaybe "contradiction in the matrix"

    allX : List (Maybe Float)
    allX =
      solveForCoord Tuple.first

    allY : List (Maybe Float)
    allY =
      solveForCoord Tuple.second

    allXY : List (Maybe XY)
    allXY =
      List.map2 (Maybe.map2 (\x y -> ( round x, round y )))
        allX
        allY

    solved : Dict Name (Maybe XY)
    solved =
      List.map2 Tuple.pair namesReachableFromGoal_ allXY
        |> Dict.fromList
  in
  Dict.get goal solved
    |> Advent.unsafeMaybe "didn't find goal"
    |> Advent.unsafeMaybe "goal was undetermined"


reachableNames : Set Name -> List Name -> List Hint -> Set Name
reachableNames seen todos allHints =
  case todos of
    [] ->
      seen

    todo :: rest ->
      if Set.member todo seen then
        -- skip
        reachableNames seen rest allHints

      else
        let
          ( haveTodo, dontHaveTodo ) =
            allHints
              |> List.partition
                  (\hint ->
                    List.member todo (names hint)
                  )

          newTodos =
            haveTodo
              |> List.concatMap
                  (\hint ->
                    List.filter ((/=) todo) (names hint)
                  )
              |> Set.fromList
              |> Set.toList
        in
        reachableNames
          (Set.insert todo seen)
          (rest ++ newTodos)
          dontHaveTodo


compute1 : Input1 -> Output1
compute1 input =
  solveEverything "SHOVEL" input


compute2 : Input2 -> Output2
compute2 input =
  solveEverything "X" input



-- 4. TESTS (uh-oh, is this problem a hard one?)


tests1 : List (Test Input1 Output1)
tests1 =
  [ Test "example"
      """A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"""
      Nothing
      ( 10185, 13797 )
  ]


tests2 : List (Test Input2 Output2)
tests2 =
  []



-- BOILERPLATE (shouldn't have to touch this)


input_ : String
input_ =
  """
N is between NNHWTD and JH
VCDNFS is -66,+162 from MSJSS
JTK is -27,-142 from CCGTQJ
CDF is -19,+21 from BW
DGVMMK is between TDCN and FFS
MQC is between FRJTJ and FHJWJ
CMVCQT is +119,+24 from DCP
VTPJ is +107,-43 from CTPDSP
GNMVPQ is between MCJ and MWV
QGQT is between GPSV and GMWN
SHK is +371,-148 from CR
VDPS is between DP and JPB
NKKMFD is between PVHCDW and KRQ
SCFCR is between MTWDMC and B
WSQ is at 9718,14441
RRTSKF is between RKPMM and PVJT
KHQWD is +57,+154 from MVM
WWKTFP is +22,-99 from MB
JF is -135,+225 from VWH
QJMQNK is -18,-195 from VJTSD
PFKT is between GBNFK and WQ
HSFGFV is between HFS and JRVFC
ND is between RMCK and VM
MFJ is between SBCRGG and JCR
RHMS is between NJWWWC and GHSF
MQC is at 16844,12412
VGV is at 10599,14671
QNRF is between BR and HK
TSCG is +153,+18 from KPWBT
JPDKGB is between TFCKG and FDPVM
WJP is -37,-193 from VVFJ
VHGM is at 17347,12768
PD is -30,-30 from NFHWM
VQP is -50,-277 from TJNKR
BNGQ is +76,+24 from JJV
PP is -141,+95 from MKK
PG is +148,-76 from FFV
HF is between VPS and GDJVKW
RSND is -228,+69 from MH
RFTN is between CH and DJTVQQ
SRBVJW is +61,+13 from SM
KTWP is -17,-47 from SBWV
MGGKW is -160,+236 from QSCSDJ
GRQP is at 11155,15869
PWTRC is between KV and CMVCQT
QTRGHT is between RVRNW and FNGRF
SWNNP is between WNMSK and PRDN
FKRVR is at 17149,11754
NSGVVS is +426,+77 from C
KTFGRT is between CJ and WCT
DJRQH is +107,+238 from RRTSKF
KCB is between KH and VCW
VRBM is -244,+353 from VBGFM
FRJTJ is between TRVKV and MD
DMVR is between MH and KRVNB
RC is between JSR and FRKDB
TTBK is -231,+43 from BPS
TPPSHD is at 19528,12710
GQB is between VTPJ and BBC
TB is between WN and TSQPQC
CDNBPN is between GTJR and FNBSK
VCDNFS is -66,+162 from NHGTP
VVNPWG is at 10401,15281
PTRCH is +130,-136 from MDJJP
WCT is +68,-150 from QBFPJH
NJSF is +90,-121 from MKBDPV
FMBJQ is -66,-210 from CHMT
DHR is between PHCRSG and BJ
MRK is +56,+84 from VPS
FTHNBR is at 19821,12058
DT is between TJNKR and KRQJ
KBNGMF is between KGD and VKJVPV
SWJ is +315,+255 from NCGS
SJN is between MFF and KPQVQT
TQG is between QQRG and KCTP
NNNBH is +99,-84 from VQ
FHGN is between BPS and FTTBF
NNGJ is +276,+95 from HCQV
RDTWV is at 9838,14752
KW is between GJPK and RCHB
PMRTN is -244,-271 from DWQCR
TR is at 17157,12504
GPRQHH is between JRSW and BQSCN
PFNTBV is -37,-193 from VVFJ
NSGVVS is between KWG and QTKC
VRKFR is -375,+125 from FJBKMW
JFWPMH is between KW and QHCPVN
SBWV is -176,-4 from KG
SGRMC is -221,-53 from GGBC
CHQRSG is +106,+62 from FTR
TPCJ is +325,+248 from WHHV
QKKK is between BVF and TTBK
PMRTN is -244,-271 from VD
TSMBPN is +21,+124 from DC
FKVKCB is -98,+52 from CQF
MMV is between CVWS and MKG
KK is between CJDQG and BPTBF
FM is at 10389,15077
KBNGMF is -246,-88 from VKWN
MSJSS is -352,+210 from BHHMS
QNRF is +160,-246 from BP
BVHNQJ is at 17809,12916
FNGRF is between FFJ and BPRGV
DMVR is between BF and KWFWQ
HQMV is +54,+243 from VGR
NDWSMS is between MD and TRVKV
FBBD is +18,-132 from DF
M is -152,+35 from S
MTTM is between NNV and CDD
WNDBDP is between WN and TSQPQC
WVBC is +93,+187 from RBPNM
BJFFFG is between V and GJBH
KCB is between GNMVPQ and KH
JT is between TVFP and GF
BWSP is -52,+48 from GWMM
PT is between BKDTK and PJWHQ
RHFVFJ is between VQSJBC and JBVBTT
BMKNH is +130,-68 from KJKTJ
CH is -54,-119 from WSFGV
DCPGB is at 17212,12574
SGH is between RTHC and FDJJ
RJB is -59,+72 from QCCGQ
PGWDBQ is -101,+4 from FDV
KWRVG is +93,+90 from DRT
HKQ is between KHSGQ and JFDT
RJNNN is +391,-176 from VVJW
KD is between FH and QQ
WNJC is at 10235,15503
GBMP is at 10464,15218
SWNNP is +72,-59 from DQ
QQRKD is between FJB and QFHWSD
NSD is +262,-44 from RDRVN
FTHNBR is +289,+13 from NGD
GVK is at 17786,13148
DRWDC is +398,-347 from BQRW
Q is +223,+11 from HFSCV
KTTNPF is -173,-120 from DCDSP
JNVHWW is between QVQV and GGTVJ
VCVWQQ is -156,-150 from NMFD
BGQSWV is +44,-272 from DGHMJ
BWRHMC is -156,-150 from NMFD
JBS is at 19146,12961
DB is -54,-9 from QDQV
BRVDN is between SK and CHMT
GKGJ is between RDHS and TTGVG
STHK is between WHFD and QM
RHWF is +173,+120 from SFHG
KF is -69,-150 from NNWM
GNVG is at 18385,12089
WKFBSH is between BSKRC and PCG
SCPTNS is between HSGQ and JKNT
KRVNB is between TSSQT and FRJTJ
NMMCG is +23,-149 from RTVFMS
K is -6,-87 from FMFVP
MJBSN is between CVSNBW and QWW
MWQDTT is between MGTFMV and FVGR
HKCV is between GKKJ and FMBJQ
FT is -106,-201 from RMCK
RTVFMS is +22,+177 from GJPK
RDBQJW is between DRWDC and WBRK
JSQPK is -22,+217 from DBSR
TMQJHB is -132,+63 from KBVVSS
MRQ is between BMNMC and TPPSHD
WBWPN is between VRB and SGH
SCPTNS is between X and HSGQ
QC is between RRBRD and HBJ
BRHKKS is at 10309,15285
QMFVRC is +58,+137 from PWVTCH
HPJ is between CCVDM and WF
JQJJG is between JHCF and FGFQ
VRVJWD is at 18440,11829
TGGTQ is between JJVRN and WKFNPN
HH is between JTKSHH and GH
HTG is at 17066,12914
CM is +37,+72 from KFHQ
CPD is -130,+68 from JQBV
HM is at 11473,15517
TF is -222,+16 from JVK
ND is +202,-9 from HGQ
KPQVQT is +111,-53 from WSFT
NNCT is +54,+159 from RDTWV
TNSKF is between RWGTTH and SW
NNSWG is at 9566,14452
SDCKF is -221,-6 from QP
BS is at 10604,14924
BWRGW is between PKNTMD and DQ
JBCDB is between TSTVFV and GDJVKW
CGQNW is -71,+107 from HGDFK
FTDG is +84,-16 from WK
HK is between SWV and PQT
MWD is between VRKFR and FBCCGJ
NMGPPV is +47,+50 from KTWB
QHCPVN is at 17847,12262
TSSQT is +131,+394 from PCDJW
QFBQ is between GQ and DWJWPS
TMQCGV is between CMD and RR
PWVTCH is between CGSMH and QTRGHT
DBSR is +202,-9 from HGQ
MR is -124,-196 from GWGQRN
PNPK is +153,+18 from KPWBT
MKVMC is +40,-115 from RQNW
FKJNN is at 17711,11862
VSFMNS is between FMVR and BJFFFG
HCQV is between WVBC and TNSKF
JNQDW is +100,+159 from GHVVRM
VH is +23,-113 from PQCTMQ
NMGPPV is +47,+50 from FMMSMH
DQDN is -155,-16 from GJJ
RNQH is between GQPWV and BTDHT
QTKC is between WG and VFVJB
QV is +125,-95 from JNFM
SJMKM is between BWQ and WCQDP
NMDV is between PDF and TPT
QRQDF is -98,+60 from QWW
PF is -146,-125 from FMN
NW is -262,+422 from BRVDN
GVP is between QFVNB and NJBGMJ
WDTWC is +106,+62 from FTR
DN is at 17284,11614
JCB is between TRVKV and FQPWF
DD is between BCQBH and NPFNV
GMDKSH is between CGFNT and HCQB
RVRNW is -273,+429 from WPRJB
NHD is between BDR and TT
WGTPN is +42,+103 from PVKMP
TNHD is between TFCKG and FDPVM
QJCSP is between TMQJHB and RCTCS
HGNWD is -159,-154 from WGB
MQ is between RNQH and RNTFF
TTWV is between VSFCV and JKNT
MNNS is between KC and RCGDQ
PW is -273,+429 from WPRJB
NCGS is +105,-60 from CHM
MWRS is between CJN and ST
SM is between PRW and CMBVG
GD is -132,-92 from FTHNBR
HGDFK is between QS and FT
J is between KTFGRT and R
NHD is between KJHTTG and DCR
JVPHJ is between DG and JJV
CSP is between MNPSWM and DV
QK is -5,-10 from KN
JSR is between DNMVCD and VKBGSG
HPVPQN is -122,+216 from RV
PBM is +41,-120 from VKKPHD
NFHWM is between QQ and FH
TRGR is between SPVPWC and CPWBBN
RBPNM is between GNQ and RNJV
CJV is between NJQFF and TCDR
HKCV is between MWV and MCJ
RDHS is +258,-280 from JP
MPBSD is between GKGJ and KQ
RWGTTH is between WRWCG and NFR
FPMM is at 16002,11051
CFTT is at 10482,14881
WVDDQ is -238,+8 from GDF
NJDFG is at 10249,15615
MTSR is at 9905,14738
KBKCWK is +305,+225 from JTB
VMRB is +32,-19 from DV
DGK is between PPGKR and DHGWV
JVFH is +29,-60 from QSM
FHPD is -229,+190 from BCQBH
MWCWP is between CMNJCC and NNFW
DFJG is at 9887,14952
JRSW is at 10381,14874
QB is at 18258,11941
DRS is between DG and GMWN
KCTP is -161,+164 from MSPNHS
PM is between FCD and NHH
SBQ is +17,-23 from CRGPBG
KK is between TKJSNK and VNHTV
CDNBPN is between SNRQK and VQ
B is between SBWQP and QJFQC
STHK is between FJBKMW and JFGWN
NCBC is +7,+101 from GDS
VM is +106,+201 from QS
NPCT is +104,+289 from JCB
GQPWV is -305,-338 from CR
PSM is at 10895,15571
HSGQ is between RDQKG and CTPDSP
JWJ is between MSPNHS and GK
CHDR is between PRRMC and RG
WTFDQH is between JBG and FDV
DJRQH is +107,+238 from GC
SW is -15,+227 from TK
VD is at 18336,11956
NWHB is at 9930,15009
QQTG is between HPGVG and PDF
TPW is at 17384,12702
FPMM is between BWSP and NB
DJJ is at 10460,15019
BTWMWD is -23,+113 from CST
FDJJ is between MJB and HS
FJNJ is +151,+4 from PBPRP
RG is between HMH and DF
PHRKKM is -276,+109 from PV
QMFVRC is +58,+137 from TR
S is at 10164,15038
NJQB is -119,+286 from QHTCG
QT is -17,+145 from NSHP
BWRGW is between HMSG and SWNNP
QKNGS is -37,+156 from VGV
PVDSM is between PBCTDN and TRGKT
HTSNSP is between QKNGS and FVNCR
DWJJ is between PHCRSG and JSSJPM
NCBC is -399,-127 from FQB
CCCVS is +125,-231 from TRMGBF
HBVBV is between GF and TVFP
KSVHNV is +84,-31 from BVHNQJ
KWRVG is between RRKDBP and P
RDRVN is between DCP and CNDG
WKFNPN is at 17861,12950
TTGVG is between QG and WBCSQS
DVHT is +218,+169 from CQTN
MGTFMV is between JPB and DP
QRWVD is between SV and KFHQ
KG is between KTTNPF and SFHG
DCFP is at 17140,10745
NM is between RSW and QKRKBW
CHDR is -189,+178 from QRWVD
SRWPDR is between SJ and HDGNV
JWP is between TTBK and FHBMTM
PQT is between JHCF and FGFQ
GDF is between HM and GRQP
HSF is at 10753,14548
HQHHRM is at 19062,11686
GMB is +9,+40 from CJPDQ
PVKMP is +32,+278 from TMKB
WW is between HVGWQT and MKBDPV
JNVHWW is between FVGR and GGTVJ
CFHWKS is +189,+37 from WHFD
WBCSQS is between N and TJHBF
HPGVG is between FB and KF
JJ is between THMBKN and HHFBP
TV is at 10030,14703
GGBC is -178,+199 from MSF
FBNJSD is at 10235,14446
GK is +161,-164 from QQRG
CNQCQF is between TWSFPM and HCGGP
SCV is between RTPKS and NJQFF
QHJ is +217,-6 from FFCVPB
PQKBFC is +25,-159 from TH
JCPD is between BBCGNR and WT
DWRJFB is +17,-100 from KVMFS
JKWC is -74,-151 from FWJ
WVGMF is between DJJ and SNJN
DD is between QV and VK
NDWSMS is at 19303,12139
BKGK is +175,+161 from KFJ
TB is +83,-389 from WHG
JBCDB is between TSTVFV and GCB
MGGKW is -160,+236 from THPFGN
TK is between CDF and JWVMFP
KQDMJS is at 18139,11677
C is between PRRMC and JQJJG
NB is -95,-147 from BBCGNR
VQSJBC is +209,-173 from DPHTCP
QJFQC is between FQTQHV and JNQDW
RBDBJF is +28,-93 from QSM
JCCKD is +32,+278 from TMKB
DT is between PQKBFC and GTW
SHOVEL is between DDC and SDQR
RW is +132,-63 from RCTCS
RNJV is +244,+135 from NNSWG
CFHWKS is between GWGQRN and PC
CF is at 10357,15330
RMSDBJ is -54,-119 from WSFGV
HKQ is between GHSFS and JFDT
WJJVC is +104,-186 from WWKVB
GHSF is at 17929,12162
TSMBPN is +21,+124 from TTRTMV
SHK is between FHPD and SPQQRG
HF is between VPQCM and HSRRFK
GNQ is at 10126,14741
QJMQNK is -18,-195 from CWVM
MWRS is +72,-37 from TNHD
NNHWTD is at 10660,15520
QHTCG is at 17968,12064
CJV is at 16382,11249
DWJJ is between GQVWQJ and BWRHMC
MMV is at 17113,12027
WDV is -206,+167 from VF
JRV is between NK and PHRKKM
MWCWP is between WR and FQB
VMG is +16,-276 from FKRVR
NJQB is -119,+286 from CFDTMC
PVDSM is +204,+107 from SNPR
RN is at 10036,15439
KRHCQ is -175,-161 from MSSBS
RMR is at 10714,15031
RTPKS is between RRBRD and WJJVC
BGFTK is -352,+210 from BHHMS
HGJ is -3,+5 from NVQ
SP is between KQNTVC and SCFCR
FBFSR is at 9768,15181
CSP is between MNPSWM and QSM
KVPDJV is between SN and KQDMJS
DVJ is between WM and NCBC
JMJ is at 18577,11644
VQMQ is between VTRT and MGKGBW
NMMCG is +23,-149 from CHQRSG
QSW is between HJNW and HHQFM
RVFP is between TPT and QS
CGSMH is between BBPTSR and RHFVFJ
MVGKQ is between MTSR and DFJG
MTCHB is +305,+225 from JTB
JNTKSP is between CGFNT and HCQB
GQVWQJ is at 17959,11620
FMMSMH is between PQCTMQ and BTWMWD
WMJDWP is -98,+52 from CQF
VKBGSG is +109,-134 from KMTGDW
DCSKWP is between WVB and GPSV
GCB is at 18286,12102
TPT is at 18344,12952
QD is between KWFWQ and BF
RHMS is between PWTRC and NJWWWC
TNQ is -125,+95 from VK
WHCGK is at 17806,12859
SJKJCT is between NGK and JT
FJP is -17,+425 from GNVG
FW is between CWVM and GQG
MJB is between VH and CST
GCPTW is at 18498,11538
FMN is at 17266,11796
WW is +61,-195 from PHV
NS is -151,+181 from WC
SJN is between MFF and GCPTW
NKMVQ is between VKJVPV and KGD
FDJJ is between QCSN and WFVNRJ
CTF is +74,+133 from FM
KDTJF is +26,-49 from GBMP
JS is between RMR and TV
JTR is at 18294,12004
PF is -146,-125 from KC
JRVFC is -82,+258 from FFBGT
SPPQ is between GPH and WKKPW
VPQCM is between BRVDN and PQFK
DKQ is -245,+61 from FKTMFW
RCGDQ is between JMJ and WMJDWP
GHSFS is between GMB and HVGFQH
WWWTFK is between JWFG and PVJT
RHV is between WWKTFP and VRDBJQ
PP is -246,-88 from VKWN
GCQ is at 18199,12770
TRGKT is between NNFW and CMNJCC
CM is +37,+72 from HWQGV
PMQP is between SHMV and CPC
WDNFK is at 10172,14713
BQSCN is at 10055,14668
QCCGQ is +111,-53 from WSFT
BW is at 10536,14602
FJQSQK is -326,+143 from JVPHJ
RHVW is between PMQP and SP
DRFWJS is +197,-13 from WDV
DBMPGD is between NJDFG and WNJC
DDC is between RHVW and VSFMNS
VF is +21,-47 from CCCVS
SJKK is between SN and VKJVPV
BP is at 19092,12274
WQ is between JCB and TH
QDQV is at 16799,11608
MSF is +102,+147 from VJTSD
RFTN is between GGCMR and WS
HQFGH is at 10042,15547
PBPRP is between FCK and JKST
HBVBV is between NNWM and FF
TTN is at 18060,12543
SND is between QGN and BFGNBB
JJVRN is at 18233,12254
MCV is between WVGMF and PSM
FVCT is between JWKGDB and WNDVGD
FF is +69,+150 from FB
PWGRR is between RHV and GTRBT
SGRMC is -221,-53 from CW
GJJ is between PWQB and NJSF
MFM is between NJNM and VDPS
WKKPW is +39,+18 from K
FVNCR is +137,+171 from FBNJSD
SNPR is -276,+109 from PV
MWGVKT is -155,+96 from VGGJC
TJHBF is +237,+228 from VVNPWG
PGWVMT is +249,-79 from HT
TCSH is at 9915,15322
TWSFPM is at 17437,12456
PFCSPH is +47,+384 from PKNTMD
PM is between FCD and CVWS
CQTN is between GGSW and NQB
WKFBSH is +10,-137 from MKQCJC
WBWPN is between MWGVKT and VRB
QB is -250,-27 from SPGF
HKMTK is at 19061,12504
KJSNKW is -109,+134 from DNMVCD
FGR is -3,+5 from NVQ
KCB is +207,-100 from TWN
NPPFW is at 17011,12722
QVK is -18,-23 from VGGJC
FMVR is between J and F
CNDG is -119,-24 from KV
DGVMMK is between SBCRGG and JCR
MKK is between BPWP and CTPDSP
NJNM is between RQH and JCCKD
WQFJW is between SWJ and VJBMQQ
HCSW is at 18438,11550
HJ is at 19013,12752
BBPTSR is at 17103,12601
VMG is +16,-276 from FJB
FQTQHV is between MVGKQ and M
WVCT is at 17334,12755
DBJ is at 9846,15023
QQRKD is between NHH and QFHWSD
DRS is between GMWN and DN
GC is between BVF and BJJQWW
CFN is between TDCN and FFS
JP is between HKR and BRHKKS
JFTKH is between CJDQG and TCSQWD
SNKKH is at 9757,14820
WJP is -120,+26 from CSDHBS
WF is -27,-142 from CCGTQJ
KHWQS is at 10235,15751
VRBM is +17,-23 from CRGPBG
JD is between TKJSNK and VNHTV
DQDN is -155,-16 from BBW
JJ is between THMBKN and DJTVQQ
THPFGN is +10,-137 from MKQCJC
SD is at 10939,14946
DPHQSD is +40,+186 from MW
WCRHG is between CGKW and PPNM
KVMFS is between GS and KWS
FKTMFW is between WS and GGCMR
CFVHMQ is -162,-214 from JQBV
TSCG is between DVKHVK and WC
RNTFF is -135,+113 from P
VP is at 17461,11386
PFNTBV is between FCK and JKST
RC is between FRKDB and BPTBF
WTFDQH is +210,+162 from GQB
TMQCGV is between CJPDQ and VWNR
JRV is between PWGRR and NK
JPDKGB is between DJDJTN and NS
BNGQ is +76,+24 from KC
VNNP is between RF and MNF
SCW is between QW and HJ
QSW is +391,-176 from VVJW
JTR is between VRVJWD and NM
QQTG is -126,-119 from PK
QRRKST is between GS and KWS
TSK is between JFWPMH and NHHRK
TR is +85,+0 from WJNRT
GHVVRM is +8,+13 from WSQ
MRQ is between QSCSDJ and BMNMC
GM is +105,-38 from NVSP
MN is between SMCFD and BBW
QJCSP is between JTKSHH and GH
QFBQ is between DWJWPS and KW
VGR is at 10513,15005
JRDKCP is -187,+89 from HSF
FWWRB is between DQSVFJ and DHR
FJQSQK is -326,+143 from GTW
JD is between DGJKJ and PGWDBQ
DCPGB is between GRJW and WVCT
SRWPDR is between HDGNV and FBV
VCVWQQ is at 17437,11968
RF is at 10761,15097
QBFPJH is between Q and DRFWJS
NSD is +262,-44 from NCGS
BWRGW is +173,-41 from PBCTDN
PVDSM is between BTVKG and MN
TD is at 10079,15100
MJB is between QP and CNGS
JSSJPM is +36,+33 from QCSN
NJNM is between RQH and RJNNN
CK is +83,-389 from WHG
DKQ is -245,+61 from PRBM
PJWHQ is between DBJ and WDNFK
TSK is between SRBVJW and NHHRK
WWWTFK is between JWFG and BGFTK
NPCT is +104,+289 from PG
BHBKV is +17,-145 from TG
CGKW is -99,-143 from VBGFM
JWJ is between WGTPN and BB
DMPCVQ is between BWQ and WCQDP
NPFNV is +229,-190 from SPQQRG
HK is between SWV and MWD
GKD is -250,-27 from SPGF
KSVHNV is between QTKC and KWG
NHGTP is between TDFF and QHR
H is +151,+248 from BMNSG
PTJMF is +38,+32 from BS
BKBPW is +39,+169 from MTCHB
CJ is between HQMV and D
RHCM is between CVNPDP and PDH
QW is between GDDFS and RMSDBJ
SDQR is between PBM and HQ
GTJR is between WGB and QJRHBD
BHD is +24,+75 from WHVB
CPWBBN is at 10255,15146
DVHT is +218,+169 from DVJ
WK is between FFCVPB and DCFP
JTDBKP is -78,-254 from PRW
T is at 10188,15651
TQRKFM is between TT and BDR
RSW is +284,-113 from RR
KN is between PFS and WGD
SJRMNJ is at 18468,11502
GM is -149,+55 from QK
TQRKFM is between CBGC and TPW
RFRJ is between JCPD and RBDBJF
MFJ is -137,+290 from HQHHRM
MN is between SMCFD and JKWC
KVPDJV is between TMM and SN
G is between VNNP and PTJMF
CMD is -284,+113 from QKRKBW
FW is between SDCKF and WH
WR is +399,+127 from WM
KQ is between FFWWJQ and DBMPGD
PBG is between BQRW and DRB
MRK is at 18370,11904
SCW is +105,-99 from QC
RDBQJW is between RKPRHV and MR
GJBH is between FBFSR and NWHB
MKG is between FFJ and BPRGV
WGDDS is between MSSBS and BKGK
FVCT is between WNDVGD and QVK
GQG is between TQGR and NNNBH
GQ is -65,-14 from CSDHBS
PFKT is between VB and GBNFK
JFGWN is +375,-125 from FBCCGJ
DWRJFB is +17,-100 from DMPCVQ
KTWB is between FFCVPB and VV
PC is +124,+196 from RKPRHV
SJRMNJ is between VPGJR and KD
JVK is +145,+380 from SNKKH
SBWQP is between TJNWNC and NNCT
PQW is between DHR and DQSVFJ
WT is +95,+147 from BWSP
MTTM is between NMDV and NNV
QRRKST is at 17869,13259
SKGH is +80,-200 from VV
WHCGK is between GVK and RTG
CNGS is +221,+6 from WH
PTRCH is at 16994,12176
JBG is +101,-4 from DGJKJ
BCDVD is between GN and FNBSK
DMVK is between KMTGDW and KJSNKW
KBKCWK is at 19597,12836
HQ is -355,+45 from H
GM is -149,+55 from RQNW
PGVSKG is -22,+99 from VRDBJQ
SMKV is +28,-129 from RKPRHV
VDPS is between HHQFM and HJNW
BGQSWV is between VCW and JWKGDB
JTK is between BHBKV and NSHP
SJKJCT is between GCQ and NGK
DVKHVK is +151,-181 from DJDJTN
CSDHBS is +399,+72 from HB
HFSCV is between TF and HSFGFV
SGHQ is between CPD and KJKTJ
SR is +103,-85 from BFGNBB
WFVNRJ is -36,-33 from PHCRSG
FWWRB is +15,+58 from FHBJFN
NFR is at 10918,14354
VQMQ is -140,+115 from PDH
PK is between PPGKR and DHGWV
JWVMFP is at 9669,14643
DCR is -99,+266 from QHR
HNQTSH is between DSFW and HWQGV
VHGM is between RW and KBVVSS
SND is between QGN and QM
HTG is between HN and DPHTCP
KQNTVC is between PT and G
GMDKSH is -159,-154 from WGB
GVP is between DMVK and QFVNB
RTHC is at 17340,12065
SBQ is +22,+177 from GJPK
HPJ is between NKMVQ and CCVDM
FMFVP is at 10369,14670
TQG is between TG and QT
NKKMFD is between KRQ and FKVKCB
CDD is at 18030,12736
WB is between GW and PQW
NNP is between TFRW and VFVJB
RKPMM is +61,-195 from PHV
PBG is -156,+75 from SJMKM
WB is between GW and QW
QG is between CF and MCV
SCV is between GTJR and NJQFF
DB is +104,-186 from WWKVB
RJB is -59,+72 from RV
QCSB is +40,+186 from MW
HGDFK is between HMKWR and SWJ
R is between SQGPB and SPPQ
VWSPC is +89,-207 from HH
CMMNG is at 17694,13075
ST is +35,-249 from BJKSTK
CPC is between JS and CFTT
PGWVMT is +249,-79 from CBGC
FJP is -17,+425 from HSRRFK
VKKPHD is -19,+172 from NNGJ
GJDBRK is +36,+115 from KDTJF
RRKDBP is +135,-113 from RNQH
HW is between HGJ and GTRBT
HVGWQT is -90,+121 from PWQB
VCCDVS is between VFVJB and TFRW
MTCHB is between TNQ and JNFM
PH is +112,+107 from FWJ
QVQV is -408,-20 from NNP
MQKS is +116,-80 from MJBSN
KQQCJ is between WKFBSH and QC
KRQJ is +49,-160 from BSKRC
PNPK is between HMH and MDJJP
BMNSG is -52,+342 from HTSNSP
CVSNBW is +98,-60 from MVM
GQPWV is +24,+75 from WHVB
JWP is between WVB and GPSV
PCDJW is at 19128,11723
TTWV is between VSFCV and CGQNW
BPWP is -107,+43 from BBC
SNJN is at 10698,14903
WRWCG is +28,-163 from JRDKCP
SR is +103,-85 from RTG
F is -79,+32 from BBN
FFWWJQ is at 10430,15639
FKJNN is -260,-13 from RCFFG
JDKQ is between SPGF and VNHTV
BFST is between WVCT and WQFJW
KBBTFD is between DWQCR and TTRTMV
MWQDTT is +129,-207 from SV
QD is between BMKNH and JQBV
VB is between GGSW and NP
JSQPK is -22,+217 from HW
TJNWNC is at 9684,15201
CW is +34,-17 from MQ
BKDTK is +156,-130 from CTF
NPPFW is between MNWCQ and BJKSTK
SQGPB is -84,+275 from GPRQHH
TGGTQ is between DGK and NJBGMJ
TRMGBF is between RN and HQFGH
MNF is at 10611,15383
HKR is at 10079,15305
HT is at 17460,12428
FGR is +93,+90 from DRT
RSND is -228,+69 from HKMTK
TPCJ is between TTN and CMMNG
NQB is between QRQDF and MVM
TCSQWD is at 18006,12535
FQHGF is at 10098,14962
JH is at 10516,15046
BSKRC is at 17424,11970
BB is between MB and PGVSKG
HNQTSH is between WHHV and DSFW
W is -74,+312 from MPBSD
FBBD is +18,-132 from KD
FRKGMG is between JBS and KQQCJ
HGNWD is between WNDBDP and PPNM
FWWRB is +289,+13 from NGD
HN is -209,+173 from JBVBTT
SK is +66,+210 from GKKJ
KPGNC is +78,-267 from WSFGV
CNQCQF is at 17294,12150
MMWF is -217,+128 from QFVNB
DPHQSD is between QNRF and DC
VWNR is -9,-40 from HVGFQH
VCCDVS is between KHSGQ and FHGN
SNRQK is -99,+84 from TQGR
SPVPWC is -63,-211 from T
DRB is -398,+347 from WBRK
SCRTJ is -194,+193 from NP
FBV is between MQC and FFV
RFRJ is at 16380,11080
NC is +86,+227 from TTRTMV
SKGH is -135,-45 from VP
MVSV is between CFN and PVHCDW
JNTKSP is at 18867,11724
WQFJW is between VJBMQQ and JFTKH
RCFFG is between CTPS and JTDBKP
MQKS is +116,-80 from DGHMJ
BCDVD is between GN and VMRB
HHFBP is at 19043,11871
TDFF is +99,-266 from KJHTTG
RCGDQ is at 18655,11702
VQP is -50,-277 from HCGGP
HFS is between TCSH and TD
VJTSD is between NMMCG and NPRCQ
RMSDBJ is at 18289,12295
RHCM is between MG and CVNPDP
FTDG is between KRHCQ and KFJ
SHMV is -166,-148 from SD
MGKGBW is between PRDN and WNMSK
CK is between QCSB and RV
SCRTJ is +3,-48 from PW
GPH is at 10206,14839
MG is between SGHQ and WDTWC
PRBM is between PFS and WGD
WGDDS is at 17511,11163
MTWDMC is at 10191,15359
V is between W and GJDBRK
GRJW is +103,+136 from SJ
VTRT is between BHD and KTWP
FFBGT is between QMHRP and FQHGF
JF is -135,+225 from TMM
CMBVG is +78,+254 from CTPS
PH is +112,+107 from VWH
BRGJR is -46,-108 from FTTBF
PD is -30,-30 from VWSPC
FRKGMG is between DCDSP and RHWF
SJRMNJ is between HCSW and WKWSRC
CJV is -219,-68 from RRBRD
FTTBF is +231,-43 from FHBMTM
MVSV is between MKVMC and WCRHG
MNWCQ is -35,+249 from CJN
GKD is between CFDTMC and KBBTFD
QMHRP is at 10112,15076
MKQCJC is between CBHNKB and PMRTN
PFCSPH is +47,+384 from FJNJ
DCSKWP is between BJJQWW and BVF
D is +230,-241 from KHWQS
WKWSRC is +16,-138 from PQFK
BBN is between WVDDQ and TRGR
SGHQ is between PHBHF and BPRGV
"""
    |> Advent.removeNewlinesAtEnds


main : Program () ( Output1, Output2 ) Never
main =
  Advent.program
    { input = input_
    , parse1 = parse1
    , parse2 = parse2
    , compute1 = compute1
    , compute2 = compute2
    , tests1 = tests1
    , tests2 = tests2
    }
