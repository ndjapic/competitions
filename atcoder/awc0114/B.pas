program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections,
	Generics.Defaults;
const
	NN = 200 * 1000;
var
	n, i, k, l, r, ans: int32;
	a: TList<int32>;
	cond: array [0 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function ReadAndSort(n: int32): TList<int32>;
var
	i, x: int32;
begin
	Result := TList<int32>.Create;
	Result.Capacity := n;
	for i := 0 to n-1 do begin
		Read(x);
		Result.Add(x);
		Result.Exchange(i, Random(i+1));
	end;
	ReadLn;
	Result.Sort;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k);
	a := ReadAndSort(n);

	for i := 0 to n do cond[i] := false;

	if k = 0 then begin

		for i := 1 to n-1 do
			if a[i] - a[i-1] = k then begin
				cond[i-1] := true;
				cond[i] := true;
			end;

	end else begin

		l := 0;
		for r := 0 to n-1 do begin
			while a[r] - a[l] > k do inc(l);

			if a[r] - a[l] = k then begin
				cond[l] := true;
				cond[r] := true;

				while a[l] = a[l+1] do begin
					inc(l);
					cond[l] := true;
				end;
			end;
		end;

	end;

	ans := 0;
	for i := 0 to n-1 do
		if cond[i] then inc(ans);

	writeln(ans);
	a.Free;
end.
