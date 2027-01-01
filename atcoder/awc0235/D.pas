program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 200 * 1000;
type
	THeap<_T> = class
	private
		FItems: TList<_T>;
		FComparer: IComparer<_T>;
		function Favorite(u: SizeInt): SizeInt;
		function GetItem(Index: SizeInt): _T;
		function GetCount: SizeInt;
	public
		constructor Create(AComparer: IComparer<_T>);
		destructor Destroy; override;
		procedure Push(Item: _T);
		function Pop: _T;
		property Count: SizeInt read GetCount;
		property Items[Index: SizeInt]: _T read GetItem; default;
	end;
var
	n, i, j, k, h, t, lo, hi, mi: int32;
	ans: boolean;
	l, r: array [1 .. NN] of int32;
	p: TList<Int32>;
	pq: THeap<Int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref x, y: int32): int32;
begin
	Result := CompareValue(l[x], l[y]);
	if Result = 0 then Result := CompareValue(r[x]-l[x], r[y]-l[y]);
end;

// HeapCompare
function HeapCompare(constref Lhs, Rhs: Int32): int32;
begin
	Result := CompareValue(Lhs, Rhs);
end;

// THeap<_T>
function THeap<_T>.Favorite(u: SizeInt): SizeInt;
var
	v: SizeInt;
begin
	v := u * 2 + 2;
	if (v >= Count) or (FComparer.Compare(FItems[v-1], FItems[v]) < 0) then
		dec(v);
	Result := v;
end;

function THeap<_T>.GetItem(Index: SizeInt): _T;
begin
	Result := FItems[Index];
end;

function THeap<_T>.GetCount: SizeInt;
begin
	Result := FItems.Count;
end;

constructor THeap<_T>.Create(AComparer: IComparer<_T>);
begin
	Inherited Create;
	FItems := TList<_T>.Create;
	FComparer := AComparer;
	{FItems.OwnsObjects := False;}
end;

destructor THeap<_T>.Destroy;
begin
	FItems.Free;
	inherited Destroy;
end;

procedure THeap<_T>.Push(Item: _T);
var
	u, v: SizeInt;
begin
	v := Count;
	FItems.Add(Item);
	u := (v-1) div 2;
	while (v > 0) and (FComparer.Compare(FItems[v], FItems[u]) < 0) do begin
		FItems.Exchange(u, v);
		v := u;
		u := (v-1) div 2;
	end;
end;

function THeap<_T>.Pop: _T;
var
	u, v: SizeInt;
begin
	Result := FItems[0];
	FItems[0] := FItems[Count - 1];
	// If the Item itself needs to be freed, free it before deleting from the list
	FItems.Delete(Count - 1);

	u := 0;
	v := Favorite(u);
	while (v < Count) and (FComparer.Compare(FItems[v], FItems[u]) < 0) do begin
		FItems.Exchange(u, v);
		u := v;
		v := Favorite(u);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k, h);

	p := TList<int32>.Create;
	for i := 1 to n do begin
		readln(l[i], r[i]);
		p.Add(i);
		p.Exchange(i-1, Random(i));
	end;
	p.Sort(TComparer<int32>.Construct(cmp));

	lo := 0;
	hi := h+1;
	pq := THeap<Int32>.Create(TComparer<Int32>.Construct(HeapCompare));

	while hi-lo > 1 do begin
		mi := (hi + lo) div 2;

		ans := true;
		for j := 1 to k do pq.Push(0);

		for i in p do
			if not ans then
			else if pq.Count = 0 then
				ans := false
			else begin
				t := pq.Pop;
				if t > l[i] then
					ans := false
				else
					pq.Push(r[i] + mi);
			end;

		if ans then
			lo := mi
		else
			hi := mi;

	end;

	writeln(lo);
	p.Free;
	pq.Free;
end.
