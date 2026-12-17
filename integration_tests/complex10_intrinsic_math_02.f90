program complex10_intrinsic_math_02
    ! The complex(10) elementary functions against reference values, also far
    ! from the origin and on both sides of the branch cuts. Where the C
    ! library lacks a long double complex function (FreeBSD), the runtime
    ! computes it from real long double functions (#20816).
    implicit none
    integer, parameter :: xp = selected_real_kind(18)
    real(xp), parameter :: tol = 1.0e-17_xp
    complex(xp) :: z, e

    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(8.5486177554806801307e-1_xp, 1.75466963537856362738e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(1.01711927949859750578e-1_xp, 1.22896107191695761265_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(1.66607906534075172892_xp, -5.25185159697713534882e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(1.18462214981710131244_xp, -1.26622653496019061553_xp, xp))
    z = cmplx(-4.0_xp, 0.0_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(0.0_xp, 2.0_xp, xp))
    z = cmplx(-4.0_xp, -0.0_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(0.0_xp, -2.0_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(1.0_xp, 1.0_xp, xp))
    z = cmplx(1.0e10_xp, 1.0_xp, xp)
    call check("sqrt", sqrt(z), &
        cmplx(1.0e5_xp, 4.99999999999999999997e-6_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("exp", exp(z), &
        cmplx(1.92381144152202857337_xp, 5.95104616276507320514e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("exp", exp(z), &
        cmplx(2.1619358382609914939e-1_xp, 5.52032850498173093513e-2_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("exp", exp(z), &
        cmplx(-2.17148149646915263359_xp, -1.19874028552088251268e1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("exp", exp(z), &
        cmplx(-8.10537302283234104331e-1_xp, -1.15539290473225960354e-1_xp, xp))
    z = cmplx(-3.0_xp, 0.0_xp, xp)
    call check("exp", exp(z), &
        cmplx(4.97870683678639429785e-2_xp, 0.0_xp, xp))
    z = cmplx(0.0_xp, 2.5_xp, xp)
    call check("exp", exp(z), &
        cmplx(-8.01143615546933714807e-1_xp, 5.98472144103956494026e-1_xp, xp))
    z = cmplx(10.0_xp, -20.0_xp, xp)
    call check("exp", exp(z), &
        cmplx(8.98860557600687873148e3_xp, -2.01089573376833321525e4_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("log", log(z), &
        cmplx(-2.72363587720836015726e-1_xp, 4.04891786285083423336e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("log", log(z), &
        cmplx(4.19164595202221603354e-1_xp, 2.97644397617516640021_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("log", log(z), &
        cmplx(1.11567879185283895169_xp, -6.10725964389208616525e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("log", log(z), &
        cmplx(1.10082958720204256435_xp, -1.6373644905707204234_xp, xp))
    z = cmplx(-1.0_xp, 0.0_xp, xp)
    call check("log", log(z), &
        cmplx(0.0_xp, 3.14159265358979323851_xp, xp))
    z = cmplx(-1.0_xp, -0.0_xp, xp)
    call check("log", log(z), &
        cmplx(0.0_xp, -3.14159265358979323851_xp, xp))
    z = cmplx(0.999_xp, 0.01_xp, xp)
    call check("log", log(z), &
        cmplx(-9.50402693240675731664e-4_xp, 1.00096756947722005387e-2_xp, xp))
    z = cmplx(1.0e20_xp, 3.0_xp, xp)
    call check("log", log(z), &
        cmplx(4.60517018598809136816e1_xp, 3.00000000000000000003e-20_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("sin", sin(z), &
        cmplx(6.73425559952578934426e-1_xp, 2.32909967312626828615e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("sin", sin(z), &
        cmplx(-1.02882939624762110003_xp, 1.78690883978050590936e-2_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("sin", sin(z), &
        cmplx(1.77398413325085137606_xp, 2.2355226542737764257_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("sin", sin(z), &
        cmplx(-2.00013567137203915206_xp, -9.81818439734819947522_xp, xp))
    z = cmplx(1.0_xp, 30.0_xp, xp)
    call check("sin", sin(z), &
        cmplx(4.49617914511997143269e12_xp, 2.88696342899946516752e12_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("sin", sin(z), &
        cmplx(0.0_xp, 3.62686040784701876774_xp, xp))
    z = cmplx(2.0_xp, 0.0_xp, xp)
    call check("sin", sin(z), &
        cmplx(9.09297426825681695377e-1_xp, -0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("cos", cos(z), &
        cmplx(7.99518995599034761957e-1_xp, -1.96177359161461224132e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("cos", cos(z), &
        cmplx(7.2959276448891971842e-2_xp, 2.51979519570583000259e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("cos", cos(z), &
        cmplx(-2.37474053961751443618_xp, 1.66998526872466379351_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("cos", cos(z), &
        cmplx(9.86697903906423982087_xp, -1.99024450781714766186_xp, xp))
    z = cmplx(1.0_xp, 30.0_xp, xp)
    call check("cos", cos(z), &
        cmplx(2.88696342899946516752e12_xp, -4.49617914511997143269e12_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("cos", cos(z), &
        cmplx(3.76219569108363145965_xp, -0.0_xp, xp))
    z = cmplx(2.0_xp, 0.0_xp, xp)
    call check("cos", cos(z), &
        cmplx(-4.16146836547142387008e-1_xp, -0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("tan", tan(z), &
        cmplx(7.27037186243520047052e-1_xp, 4.69705165967558174321e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("tan", tan(z), &
        cmplx(-1.02533206122933924259_xp, 3.78610893681477386958_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("tan", tan(z), &
        cmplx(-5.68875521231282409092e-2_xp, -9.81380487431511540396e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("tan", tan(z), &
        cmplx(-1.92175626552403340015e-3_xp, -9.9544238650095655008e-1_xp, xp))
    z = cmplx(1.0_xp, 30.0_xp, xp)
    call check("tan", tan(z), &
        cmplx(1.59245454089826668314e-26_xp, 1.0_xp, xp))
    z = cmplx(0.5_xp, -1000.0_xp, xp)
    call check("tan", tan(z), &
        cmplx(4.33616035682698384529e-869_xp, -1.0_xp, xp))
    z = cmplx(1.2_xp, 0.0_xp, xp)
    call check("tan", tan(z), &
        cmplx(2.57215162212631893567_xp, 0.0_xp, xp))
    z = cmplx(0.0_xp, -1.5_xp, xp)
    call check("tan", tan(z), &
        cmplx(0.0_xp, -9.05148253644866438263e-1_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(7.24702690423285457964e-1_xp, 3.70927803938964377575e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(-2.06308531333464174429_xp, 5.81995452599588323302e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(-1.07842508461822434373_xp, -6.03408667015195399486_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(1.99321131811211267479e-1_xp, -1.43951828774566591398e-1_xp, xp))
    z = cmplx(30.0_xp, 1.0_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(2.88696342899946516752e12_xp, 4.49617914511997143269e12_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(-0.0_xp, 9.09297426825681695377e-1_xp, xp))
    z = cmplx(-2.0_xp, 0.0_xp, xp)
    call check("sinh", sinh(z), &
        cmplx(-3.62686040784701876774_xp, 0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(1.19910875109874311552_xp, 2.24176812337542942952e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(2.27927889716074089359_xp, -5.26792167549771013957e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(-1.09305641185092828997_xp, -5.95331618505687113234_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(-1.00985843409444537178_xp, 2.8412538301340631042e-2_xp, xp))
    z = cmplx(30.0_xp, 1.0_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(2.88696342899946516752e12_xp, 4.49617914511997143269e12_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(-4.16146836547142387008e-1_xp, 0.0_xp, xp))
    z = cmplx(-2.0_xp, 0.0_xp, xp)
    call check("cosh", cosh(z), &
        cmplx(3.76219569108363145965_xp, -0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(6.39835930263180000899e-1_xp, 1.89717091519086915907e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(-9.15271913261314024241e-1_xp, 4.3802176925167180339e-2_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(1.01268833676377267568_xp, 4.78731419634773973451e-3_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(-2.01226602870873254851e-1_xp, 1.36884998477243088389e-1_xp, xp))
    z = cmplx(30.0_xp, 1.0_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(1.0_xp, 1.59245454089826668314e-26_xp, xp))
    z = cmplx(-1000.0_xp, 0.5_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(-1.0_xp, 4.33616035682698384529e-869_xp, xp))
    z = cmplx(0.5_xp, 1.57_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(2.16394836020528201124_xp, 2.93262012125959064796e-3_xp, xp))
    z = cmplx(1.5_xp, 0.0_xp, xp)
    call check("tanh", tanh(z), &
        cmplx(9.05148253644866438263e-1_xp, 0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("asin", asin(z), &
        cmplx(7.0890344096550527434e-1_xp, 3.8559098731817490857e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("asin", asin(z), &
        cmplx(-1.35462561054635846234_xp, 9.93730466037242809638e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("asin", asin(z), &
        cmplx(9.34187648093827875684e-1_xp, -1.80051966381010046905_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("asin", asin(z), &
        cmplx(-6.31739848573647430066e-2_xp, -1.82034098361109439811_xp, xp))
    z = cmplx(2.0_xp, 0.0_xp, xp)
    call check("asin", asin(z), &
        cmplx(1.57079632679489661926_xp, 1.31695789692481670871_xp, xp))
    z = cmplx(2.0_xp, -0.0_xp, xp)
    call check("asin", asin(z), &
        cmplx(1.57079632679489661926_xp, -1.31695789692481670871_xp, xp))
    z = cmplx(0.5_xp, 0.0_xp, xp)
    call check("asin", asin(z), &
        cmplx(5.23598775598298873067e-1_xp, 0.0_xp, xp))
    z = cmplx(1000.0_xp, 1000.0_xp, xp)
    call check("asin", asin(z), &
        cmplx(7.85398038397448309612e-1_xp, 7.94747604982207845378_xp, xp))
    z = cmplx(0.0_xp, -1.5_xp, xp)
    call check("asin", asin(z), &
        cmplx(0.0_xp, -1.19476321728710930409_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("acos", acos(z), &
        cmplx(8.61892885829391344863e-1_xp, -3.8559098731817490857e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("acos", acos(z), &
        cmplx(2.92542193734125508149_xp, -9.93730466037242809638e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("acos", acos(z), &
        cmplx(6.36608678701068743573e-1_xp, 1.80051966381010046905_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("acos", acos(z), &
        cmplx(1.63397031165226136224_xp, 1.82034098361109439811_xp, xp))
    z = cmplx(2.0_xp, 0.0_xp, xp)
    call check("acos", acos(z), &
        cmplx(0.0_xp, -1.31695789692481670871_xp, xp))
    z = cmplx(-2.0_xp, -0.0_xp, xp)
    call check("acos", acos(z), &
        cmplx(3.14159265358979323851_xp, 1.31695789692481670871_xp, xp))
    z = cmplx(0.5_xp, 0.0_xp, xp)
    call check("acos", acos(z), &
        cmplx(1.04719755119659774613_xp, -0.0_xp, xp))
    z = cmplx(-1000.0_xp, 1000.0_xp, xp)
    call check("acos", acos(z), &
        cmplx(2.35619436519234492881_xp, -7.94747604982207845378_xp, xp))
    z = cmplx(0.0_xp, -1.5_xp, xp)
    call check("acos", acos(z), &
        cmplx(1.57079632679489661926_xp, 1.19476321728710930409_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("atan", atan(z), &
        cmplx(6.39669766158514763589e-1_xp, 1.99881896029629272556e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("atan", atan(z), &
        cmplx(-9.91603384196141963047e-1_xp, 7.60528436007478728464e-2_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("atan", atan(z), &
        cmplx(1.30003409069661431249_xp, -1.76703704822152278983e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("atan", atan(z), &
        cmplx(-1.54594119841028698628_xp, -3.44710227616327433771e-1_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("atan", atan(z), &
        cmplx(1.57079632679489661926_xp, 5.4930614433405484568e-1_xp, xp))
    z = cmplx(0.5_xp, 0.0_xp, xp)
    call check("atan", atan(z), &
        cmplx(4.63647609000806116202e-1_xp, 0.0_xp, xp))
    z = cmplx(1000.0_xp, -1.0_xp, xp)
    call check("atan", atan(z), &
        cmplx(1.5697963281282267526_xp, -9.99998000005333317353e-7_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(6.70336742987789740056e-1_xp, 2.45732006101079720117e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(-1.20274555164396792617_xp, 1.38195171133263825124e-1_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(1.81878614736412108871_xp, -5.8622501769797537573e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(-1.76539016761838266122_xp, -1.50022500159951063282_xp, xp))
    z = cmplx(0.0_xp, 2.0_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(1.31695789692481670871_xp, 1.57079632679489661926_xp, xp))
    z = cmplx(-1.5_xp, 0.0_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(-1.19476321728710930409_xp, 0.0_xp, xp))
    z = cmplx(1000.0_xp, -1000.0_xp, xp)
    call check("asinh", asinh(z), &
        cmplx(7.94747604982207845378_xp, -7.85398038397448309612e-1_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(3.8559098731817490857e-1_xp, 8.61892885829391344863e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(9.93730466037242809638e-1_xp, 2.92542193734125508149_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(1.80051966381010046905_xp, -6.36608678701068743573e-1_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(1.82034098361109439811_xp, -1.63397031165226136224_xp, xp))
    z = cmplx(-2.0_xp, 0.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(1.31695789692481670871_xp, 3.14159265358979323851_xp, xp))
    z = cmplx(-2.0_xp, -0.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(1.31695789692481670871_xp, -3.14159265358979323851_xp, xp))
    z = cmplx(0.5_xp, 0.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(0.0_xp, 1.04719755119659774613_xp, xp))
    z = cmplx(0.5_xp, -0.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(0.0_xp, -1.04719755119659774613_xp, xp))
    z = cmplx(3.0_xp, 0.0_xp, xp)
    call check("acosh", acosh(z), &
        cmplx(1.76274717403908605048_xp, 0.0_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(7.01680432152309939593e-1_xp, 4.80035181202844001339e-1_xp, xp))
    z = cmplx(-1.5_xp, 0.25_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(-7.51420651101789769093e-1_xp, 1.38880684854007457483_xp, xp))
    z = cmplx(2.5_xp, -1.75_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(2.6465173851360263249e-1_xp, -1.37153510396168650291_xp, xp))
    z = cmplx(-0.2_xp, -3.0_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(-1.99308684580096036267e-2_xp, -1.25024194236504368363_xp, xp))
    z = cmplx(2.0_xp, 0.0_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(5.4930614433405484568e-1_xp, 1.57079632679489661926_xp, xp))
    z = cmplx(2.0_xp, -0.0_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(5.4930614433405484568e-1_xp, -1.57079632679489661926_xp, xp))
    z = cmplx(0.5_xp, 0.0_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(5.4930614433405484568e-1_xp, 0.0_xp, xp))
    z = cmplx(1000.0_xp, 1.0_xp, xp)
    call check("atanh", atanh(z), &
        cmplx(9.99999333332533334516e-4_xp, 1.57079532679489662053_xp, xp))
    z = cmplx(0.7_xp, 0.3_xp, xp)
    e = cmplx(2.5_xp, -1.25_xp, xp)
    call check("**", z**e, &
        cmplx(1.81685057633515830829e-1_xp, 8.19736962374305277144e-1_xp, xp))
    z = cmplx(-2.0_xp, 0.0_xp, xp)
    e = cmplx(0.5_xp, 0.0_xp, xp)
    call check("**", z**e, &
        cmplx(-3.54724190613077548143e-20_xp, 1.41421356237309504876_xp, xp))
    z = cmplx(1.5_xp, -0.5_xp, xp)
    e = cmplx(0.0_xp, 3.0_xp, xp)
    call check("**", z**e, &
        cmplx(5.12227076608622278848e-1_xp, 2.57499557449154219927_xp, xp))
    z = cmplx(-0.8_xp, -0.6_xp, xp)
    e = cmplx(-1.5_xp, 0.75_xp, xp)
    call check("**", z**e, &
        cmplx(-5.35369810731830032477_xp, -3.70640638198959253323_xp, xp))
    z = cmplx(2.0_xp, 1.0_xp, xp)
    e = cmplx(10.0_xp, 0.0_xp, xp)
    call check("**", z**e, &
        cmplx(-2.37000000000000000541e2_xp, -3.116e3_xp, xp))
    print *, "ok"

contains

    subroutine check(name, w, ref)
        character(*), intent(in) :: name
        complex(xp), intent(in) :: w, ref
        if (abs(real(w, xp) - real(ref, xp)) > tol * abs(real(ref, xp)) .or. &
                abs(aimag(w) - aimag(ref)) > tol * abs(aimag(ref))) then
            print *, name, z, w, ref
            error stop
        end if
    end subroutine

end program
