program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA #custom #sort
uses
	Generics.Defaults, Generics.Collections, Math;
const
	NN = 100 * 1000;
	EPI = extended(pi);
type
	TStar = record
		x, y, a: extended;
	end;
var
	notc, tci, n, i, l, r: int32;
	ans: int64;
	s: TStar;
	stars: TList<TStar>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function CustomCompare(constref l, r: TStar): Integer;
begin
	Result := CompareValue(l.a, r.a);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	stars := TList<TStar>.Create(TComparer<TStar>.Construct(CustomCompare));
	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		stars.Clear;
		for i := 0 to n-1 do begin
			readln(s.x, s.y);

			if s.x <> 0 then
				s.a := arctan2(s.y, s.x)
			else if s.y > 0 then
				s.a := EPI / 2
			else
				s.a := - EPI / 2;

			stars.add(s);
			stars.Exchange(i, random(i+1));
		end;
		stars.Sort;

		r := 0;
		ans := 0;
		for l := 0 to n-1 do begin
			while (r < n) and (stars[r].a - stars[l].a < EPI) do inc(r);

			ans := max(ans, r-l);
			if stars[l].a <= 0 then ans := max(ans, n-r+l);
		end;

		writeln(ans);

	end;
	stars.free;
end.
