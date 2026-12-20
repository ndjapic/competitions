program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	generics.collections;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, i0, j, ans: int32;
	a, prev: array [1 .. NN] of int32;
	ind: tdictionary<int32, int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	ind := tdictionary<int32, int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		ind.clear;
		i0 := 0;
		ans := 0;

		for i := 1 to n do begin
			read(a[i]);

			if ind.trygetvalue(a[i], j) then begin
				prev[i] := j;
				if i0 < prev[j] then begin
					inc(ans, 2);
					i0 := prev[j];
				end else if i0 < j then begin
					inc(ans);
					i0 := prev[j];
				end;
			end else
				prev[i] := 0;

			ind.addorsetvalue(a[i], i);
		end;
		readln;

		writeln(ans);

	end;
	ind.free;
end.
