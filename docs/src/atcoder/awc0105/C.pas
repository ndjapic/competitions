program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 5000;
var
	n, i, k, xl, xr, ans: int32;
	s: string;
	a, d: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	xl := 0;
	xr := 0;
	for i := 1 to n do
		xr := xr xor ord(s[i]);

	ans := 0;
	for k := 1 to n-1 do begin
		xl := xl xor ord(s[k]);
		xr := xr xor ord(s[k]);

		for i := 1 to k do a[i] := ord(s[i]) xor xr;
		for i := k+1 to n do a[i] := ord(s[i]) xor xl;

		for i := 1 to n do begin
			d[i] := ord('z') - a[i];
			if i > 1 then d[i] := min(d[i], d[i-1]);
			inc(a[i], d[i]);
		end;

		i := 1;
		if d[n] >= 0 then
			while (i <= n) and (ord('a') <= a[i]) and (a[i] <= ord('z')) do inc(i);
		if i > n then inc(ans);
	end;
	writeln(ans);
end.
