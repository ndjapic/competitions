program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved #internal #error
uses
	Generics.Collections;
const
	INF = 1 shl 30;
var
	q, i, x, y, fasteners: int32;
	b: boolean;
	c: int8;
	key: int64;
	d: TDictionary<int64, int8>;
	seen: TDictionary<int64, boolean>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function GetKey(x, y: int32): int64;
begin
	Result := int64(x + INF) shl 30 + y + INF;
end;

procedure update(x, y: int32; dc: int8);
var
	c: int8;
	i, j: int32;
	key: int64;
begin
	for i := x + INF to x + INF + 1 do
		for j := y + INF to y + INF + 1 do begin
			key := GetKey(i, j);
			if not d.TryGetValue(key, c) then c := 0;
			if c = 0 then inc(fasteners);
			inc(c, dc);
			if c = 0 then dec(fasteners);
			d.AddOrSetValue(key, c);
		end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(q);
	fasteners := 0;
	d := TDictionary<int64, int8>.Create;
	seen := TDictionary<int64, boolean>.Create;

	for i := 1 to q do begin
		readln(x, y);
		key := GetKey(x, y);

		if not seen.TryGetValue(key, b) then b := false;
		seen.AddOrSetValue(key, not b);

		if b then
			update(x, y, -1)
		else
			update(x, y, +1);

		writeln(fasteners);
	end;
	d.Free;
	seen.Free;
end.
