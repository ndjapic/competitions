program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, i, j, ans: int32;
	a: array [1 .. NN] of int32;
	dsu: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function find(i: int32): int32;
begin
	if dsu[dsu[i]] <> dsu[i] then dsu[i] := find(dsu[i]);
	result := dsu[i];
end;

procedure union(u, v: int32);
begin
	u := find(u);
	if find(v) <> u then begin
		dsu[v] := u;
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do dsu[i] := i;

	for i := 1 to n do begin
		read(a[i]);
		union(a[i], i);
	end;
	readln;

	ans := 0;
	for i := 1 to n do
		if find(i) = i then begin

			j := i;
			repeat
				inc(ans);
				j := a[j];
			until j = i;

		end;

	writeln(ans);
end.
